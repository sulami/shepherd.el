;;; shepherd-mcp.el --- MCP OAuth for shepherd  -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

;; Copyright (C) 2026 Robin Schroer

;; Author: Robin Schroer <git@sulami.xyz>
;; Keywords: tools, processes
;; Package-Requires: ((emacs "29.1"))

;; This file is not part of GNU Emacs.

;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.
;;
;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.
;;
;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:

;; OAuth for MCP servers that need it.
;;
;; Why this lives here rather than in omp: omp stores MCP OAuth credentials
;; per profile in its own `agent.db', but its ACP mode never reads them.
;; Measured against 18.12.4, an ACP session connects an http server with the
;; headers the client sent and nothing else -- a credential imported into
;; `agent.db' for the same URL is ignored, and omp's own `/mcp reauth' refuses
;; to run over ACP ("requires OAuth or browser flows only available in the TUI
;; client").  So the client has to obtain a token and send it as a header,
;; which is what this file does.
;;
;; The flow is the MCP authorization spec, minus everything optional:
;;
;;   1. GET the protected-resource metadata for the MCP URL (RFC 9728).
;;   2. GET the authorization-server metadata named there (RFC 8414).
;;   3. Register a client dynamically if the server offers it (RFC 7591),
;;      otherwise fall back to a configured client id.
;;   4. Authorize with PKCE (RFC 7636) in the user's browser, catching the
;;      redirect on a loopback listener.
;;   5. Exchange the code for an access token, and refresh it later.
;;
;; Tokens are kept in `shepherd-mcp-token-file' rather than in this file's
;; state so they survive Emacs restarting, and so a login is a thing you do
;; once per server.  The file is written owner-only: it holds live bearer
;; tokens.

;;; Code:

(require 'cl-lib)
(require 'json)
(require 'url-parse)
(require 'url-util)

(declare-function browse-url "browse-url" (url &rest args))
(declare-function url-build-query-string "url-util" (query &optional semicolons keep-empty))
(declare-function url-generic-parse-url "url-parse" (url))
(declare-function url-filename "url-parse" (url))
(declare-function url-parse-query-string "url-util" (query &optional downcase keep-empty))
(declare-function url-port "url-parse" (url &optional default-port))

;; Defined in shepherd-core; used by the login command's completion.
(defvar shepherd-mcp-servers)
(defvar shepherd--mcp-file-servers)

(defgroup shepherd nil
  "Run and observe omp sessions from Emacs."
  :group 'tools
  :prefix "shepherd-")

(defcustom shepherd-mcp-token-file
  (expand-file-name "shepherd-mcp-tokens.el" user-emacs-directory)
  "File where MCP OAuth tokens are saved.
Written owner-only, because it holds live bearer tokens.  Kept apart from
`shepherd-mcp-file' so that declaring a server and authorising it stay
separate, and so the declaration file can be shared without secrets."
  :type 'file)

(defcustom shepherd-mcp-login-timeout 300
  "Seconds to wait for the browser to complete an MCP login.
The listener and the pending state are cleaned up when this expires, so a
login the user abandoned does not leave a socket open for the session."
  :type 'number)

(defcustom shepherd-mcp-browser-function #'browse-url
  "Function called with the authorization URL during an MCP login.
Overridden in tests to follow the URL without a browser."
  :type 'function)

(defvar shepherd--mcp-tokens (make-hash-table :test #'equal)
  "MCP server URL -> plist of OAuth tokens.
Keys are :access, :refresh, :expires (float time), :token-url, :client-id,
:client-secret and :resource.")

(defconst shepherd--mcp-token-skew 60
  "Seconds before expiry at which a token is treated as expired.
A token that expires while the request is in flight is a failure the user
sees as an MCP error, so refresh early rather than exactly on time.")

;;; Persistence

(defun shepherd-mcp--load-tokens ()
  "Read `shepherd-mcp-token-file' into `shepherd--mcp-tokens'."
  (clrhash shepherd--mcp-tokens)
  (when (file-readable-p shepherd-mcp-token-file)
    (condition-case err
        (with-temp-buffer
          (insert-file-contents shepherd-mcp-token-file)
          (let ((entries (read (current-buffer))))
            (when (listp entries)
              (dolist (entry entries)
                (when (and (consp entry) (stringp (car entry))
                           (listp (cdr entry)))
                  (puthash (car entry) (cdr entry) shepherd--mcp-tokens))))))
      (error
       ;; A damaged file costs a re-login, not the client.
       (display-warning 'shepherd
                        (format "Could not read %s: %s"
                                shepherd-mcp-token-file (cadr err))
                        :warning)))))

(defun shepherd-mcp--save-tokens ()
  "Write `shepherd--mcp-tokens' to `shepherd-mcp-token-file'.
The file holds live bearer tokens, so the content is written to a fresh
owner-only temporary file and renamed into place.  Creating the file 0600
and renaming avoids both windows the obvious approaches leave: a
`with-temp-file' write followed by `set-file-modes' is briefly world-readable,
and writing in place can be read half-written."
  (condition-case err
      (let ((entries nil)
            (temp nil))
        (maphash (lambda (url token) (push (cons url token) entries))
                 shepherd--mcp-tokens)
        (unwind-protect
            (let* ((directory (or (file-name-directory shepherd-mcp-token-file)
                                  default-directory))
                   (coding-system-for-write 'utf-8-unix)
                   (write-region-inhibit-fsync nil))
              (unless (file-exists-p directory)
                (make-directory directory t))
              ;; The temp file has to be a sibling of the target, or the
              ;; rename is a copy across filesystems and is not atomic.
              (setq temp (make-temp-file (expand-file-name "shepherd-mcp-tokens"
                                                           directory)))
              (set-file-modes temp #o600)
              (with-temp-file temp
                (insert ";; MCP OAuth tokens; see `shepherd-mcp-login'.  Keep this private.\n")
                (let ((print-length nil) (print-level nil))
                  (prin1 (seq-sort (lambda (a b) (string< (car a) (car b))) entries)
                         (current-buffer)))
                (insert "\n"))
              (rename-file temp shepherd-mcp-token-file t)
              (setq temp nil))
          (when (and temp (file-exists-p temp))
            (ignore-errors (delete-file temp)))))
    (error
     (display-warning 'shepherd
                      (format "Could not save %s: %s"
                              shepherd-mcp-token-file (cadr err))
                      :warning))))

(shepherd-mcp--load-tokens)

;;; HTTP

(cl-defun shepherd-mcp--http (url &key method body headers timeout)
  "Request URL, returning a plist (:status :json :body :headers :url).
METHOD defaults to GET.  BODY is a string.  HEADERS is an alist.  TIMEOUT is
in seconds.  Redirects are followed, and :url is where the request ended up,
which is how the authorization redirect is read."
  (require 'url)
  (let* ((url-request-method (or method "GET"))
         (url-request-extra-headers
          (append '(("Accept" . "application/json"))
                  (when (and body (not (assoc "Content-Type" headers)))
                    '(("Content-Type" . "application/json")))
                  headers))
         (url-request-data body)
         (buffer (url-retrieve-synchronously url t t (or timeout 30))))
    (unless buffer
      (error "No response from %s" url))
    (unwind-protect
        (with-current-buffer buffer
          (goto-char (point-min))
          (let ((status (and (re-search-forward "^HTTP/[0-9.]+ +\\([0-9]+\\)" nil t)
                             (string-to-number (match-string 1))))
                (final (and (re-search-forward "^Content-Location: *\\(.+\\)$" nil t)
                            (string-trim (match-string 1))))
                (header-end (progn (goto-char (point-min))
                                   (when (re-search-forward "^\r?$" nil t)
                                     (point)))))
            (let ((body-text (if header-end
                                 (buffer-substring-no-properties header-end (point-max))
                               "")))
              (list :status status
                    :url (or final url)
                    :body body-text
                    :json (condition-case nil
                              (json-parse-string body-text
                                                 :object-type 'alist
                                                 :null-object nil
                                                 :false-object nil)
                            (error nil))))))
      (kill-buffer buffer))))

(defun shepherd-mcp--http-ok-p (response)
  "Return non-nil when RESPONSE's status is a 2xx."
  (let ((status (plist-get response :status)))
    (and (integerp status) (<= 200 status) (< status 300))))

(defun shepherd-mcp--well-known (url suffixes)
  "Return the first well-known document that answers for URL.
SUFFIXES are tried in order against the origin of URL, both with and without
the endpoint's own path appended, because RFC 9728 puts the metadata for
`https://host/mcp' at `/.well-known/oauth-protected-resource/mcp' while many
servers answer only the bare path."
  (let* ((parsed (url-generic-parse-url url))
         (origin (format "%s://%s%s"
                         (url-type parsed) (url-host parsed)
                         (let ((port (url-port parsed)))
                           (if (and port
                                    (not (equal port (if (equal (url-type parsed) "https")
                                                         443 80))))
                               (format ":%d" port)
                             ""))))
         (path (string-trim-right (or (url-filename parsed) "") "/"))
         (candidates (cl-loop for suffix in suffixes
                              append (list (concat origin suffix path)
                                           (concat origin suffix))))
         found)
    (catch 'done
      (dolist (candidate candidates)
        (let ((response (condition-case nil
                            (shepherd-mcp--http candidate :timeout 15)
                          (error nil))))
          (when (and response (shepherd-mcp--http-ok-p response)
                     (plist-get response :json))
            (setq found (plist-get response :json))
            (throw 'done found))))
      nil)
    found))

(defun shepherd-mcp--resource-metadata (url)
  "Return the protected-resource metadata for MCP URL, or nil."
  (shepherd-mcp--well-known url '("/.well-known/oauth-protected-resource")))

(defun shepherd-mcp--authorization-server (issuer)
  "Return ISSUER's authorization-server metadata, or nil."
  (or (shepherd-mcp--well-known issuer '("/.well-known/oauth-authorization-server"))
      (shepherd-mcp--well-known issuer '("/.well-known/openid-configuration"))))

;;; PKCE

(defun shepherd-mcp--base64url (bytes)
  "Return BYTES encoded as unpadded base64url."
  (let ((encoded (base64-encode-string bytes t)))
    (setq encoded (replace-regexp-in-string "\\+" "-" encoded t t))
    (setq encoded (replace-regexp-in-string "/" "_" encoded t t))
    (replace-regexp-in-string "=+\\'" "" encoded t t)))

(defun shepherd-mcp--random-string (chars)
  "Return CHARS characters from the system CSPRNG, as unpadded base64url.
The PKCE verifier and the state parameter have to be unguessable, so this
reads /dev/urandom rather than building on `random', which is seeded from the
clock and is not a cryptographic source."
  (let* ((needed (ceiling (* chars 3) 4))  ; 3 bytes -> 4 characters
         (data (condition-case nil
                   ;; A start/end offset is rejected for character devices,
                   ;; so the read goes through `head' rather than
                   ;; `insert-file-contents-literally'.
                   (with-temp-buffer
                     (set-buffer-multibyte nil)
                     (unless (zerop (call-process "head" nil (current-buffer) nil
                                                  "-c" (number-to-string needed)
                                                  "/dev/urandom"))
                       (error "head failed"))
                     (buffer-string))
                 (error
                  (with-temp-buffer
                    (set-buffer-multibyte nil)
                    (insert-file-contents-literally "/dev/urandom")
                    (buffer-substring-no-properties
                     (point-min) (min (point-max) (+ (point-min) needed)))))))
         (encoded (shepherd-mcp--base64url data)))
    (unless (>= (length encoded) chars)
      (error "Could not read %d bytes of randomness" needed))
    (substring encoded 0 chars)))

(defun shepherd-mcp--pkce-pair ()
  "Return (VERIFIER . CHALLENGE) for PKCE S256.
RFC 7636 requires the verifier to be 43 to 128 characters; 64 random bytes
base64url-encoded gives 86, comfortably inside that range and long enough
that the challenge is not guessable."
  (let* ((verifier (shepherd-mcp--random-string 64))
         (digest (secure-hash 'sha256 verifier nil nil t)))
    (cons verifier (shepherd-mcp--base64url digest))))

;;; Callback listener

(defun shepherd-mcp--start-listener ()
  "Start a loopback HTTP listener for the authorization redirect.
Returns (PROCESS . PORT).  The port is ephemeral so two logins can never
collide, and the redirect URI is built from the real port afterwards."
  (let* ((process (make-network-process
                   :name "shepherd-mcp-oauth"
                   :server t
                   :host "127.0.0.1"
                   :service 0
                   :family 'ipv4
                   :noquery t
                   :coding 'utf-8-unix
                   :filter #'shepherd-mcp--listener-filter))
         (port (process-contact process :service)))
    (unless (integerp port)
      (delete-process process)
      (error "Could not start an MCP login listener"))
    (cons process port)))

(defvar shepherd-mcp--listener-state nil
  "Alist of the pending authorization request, or nil.
Holds :params once the browser has redirected back.")

(defun shepherd-mcp--query-params (target)
  "Return TARGET's query string parsed into an alist of (KEY VALUE).
TARGET is a request target such as \"/callback?code=x&state=y\".  The query
is taken from the first \"?\" rather than via `url-generic-parse-url', which
treats a bare path as a host and moves the query into the path."
  (let ((query (and (string-match-p "?" target)
                    (substring target (1+ (string-match-p "?" target))))))
    (when query
      (mapcar (lambda (pair)
                (cons (car pair) (cadr pair)))
              (url-parse-query-string query)))))

(defconst shepherd-mcp--callback-body
  (concat "<!doctype html><title>shepherd</title>"
          "<p>Authorization received. You can close this tab.</p>")
  "Body served to the browser after the authorization redirect.
A fixed string, so its byte length can be sent as Content-Length: a browser
that follows a redirect will not finish reading without one.")

(defun shepherd-mcp--listener-filter (process chunk)
  "Collect CHUNK from PROCESS, answering once a full request line arrives.
The connection is closed on a timer rather than from inside its own filter:
deleting a process while its filter runs can re-enter the filter on freed
state."
  (let ((buffer (get-buffer-create " *shepherd-mcp-oauth*")))
    (with-current-buffer buffer
      (set-buffer-multibyte t)
      (goto-char (point-max))
      (insert chunk)
      (goto-char (point-min))
      (when (and (null shepherd-mcp--listener-state)
                 (re-search-forward "^GET +\\([^ ]+\\)" nil t))
        (let* ((target (match-string 1))
               (params (shepherd-mcp--query-params target)))
          (setq shepherd-mcp--listener-state (list :params params))
          (ignore-errors
            (process-send-string
             process
             (concat "HTTP/1.1 200 OK\r\n"
                     "Content-Type: text/html; charset=utf-8\r\n"
                     "Connection: close\r\n"
                     (format "Content-Length: %d\r\n\r\n"
                             (string-bytes shepherd-mcp--callback-body))
                     shepherd-mcp--callback-body)))
          (run-at-time 0 nil #'delete-process process))))))

(defun shepherd-mcp--await-callback (process deadline)
  "Wait until PROCESS answers or DEADLINE passes, returning the query params.
The wait is on any process, not on PROCESS: PROCESS is the listening socket,
and the browser's connection arrives as a separate client process whose
filter does not run while output is awaited from the listener alone."
  (unwind-protect
      (progn
        (while (and (null shepherd-mcp--listener-state)
                    (process-live-p process)
                    (< (float-time) deadline))
          (accept-process-output nil 0.1))
        (unless shepherd-mcp--listener-state
          (error "Timed out waiting for the MCP authorization redirect"))
        (plist-get shepherd-mcp--listener-state :params))
    (when (process-live-p process) (delete-process process))
    (when-let* ((buffer (get-buffer " *shepherd-mcp-oauth*")))
      (kill-buffer buffer))))

;;; Registration and tokens

(defun shepherd-mcp--register-client (metadata redirect-uri)
  "Register a client with METADATA for REDIRECT-URI.
Returns (CLIENT-ID . CLIENT-SECRET).  Registration is optional in the spec,
so a server without a registration endpoint uses whatever client id the
server entry configured."
  (let ((endpoint (alist-get 'registration_endpoint metadata)))
    (if (not endpoint)
        (cons nil nil)
      (let ((response (shepherd-mcp--http
                       endpoint
                       :method "POST"
                       :body (json-serialize
                              `((client_name . "shepherd")
                                (redirect_uris . [,redirect-uri])
                                (grant_types . ["authorization_code" "refresh_token"])
                                (response_types . ["code"])
                                (token_endpoint_auth_method . "none")))
                       :headers '(("Content-Type" . "application/json"))
                       :timeout 30)))
        (when (shepherd-mcp--http-ok-p response)
          (let ((json (plist-get response :json)))
            (cons (alist-get 'client_id json)
                  (alist-get 'client_secret json))))))))

(defun shepherd-mcp--store-token (url token)
  "Record TOKEN for URL and persist it."
  (puthash url token shepherd--mcp-tokens)
  (shepherd-mcp--save-tokens))

(defun shepherd-mcp--token (url)
  "Return the stored token plist for URL, or nil."
  (gethash url shepherd--mcp-tokens))

(defun shepherd-mcp--token-fresh-p (token)
  "Return non-nil when TOKEN has an unexpired access token."
  (let ((expires (plist-get token :expires)))
    (and (plist-get token :access)
         (numberp expires)
         (< (+ (float-time) shepherd--mcp-token-skew) expires))))

(defun shepherd-mcp--form (pairs)
  "Return PAIRS as an application/x-www-form-urlencoded body."
  (url-build-query-string
   (mapcar (lambda (pair) (list (car pair) (or (cdr pair) ""))) pairs)))

(defun shepherd-mcp--request-token (token-url body)
  "POST BODY to TOKEN-URL and return the parsed token response.
OAuth errors arrive as a 400 with a JSON body, so the body is what matters,
not the status."
  (let ((response (shepherd-mcp--http
                   token-url
                   :method "POST"
                   :body body
                   :headers '(("Content-Type" . "application/x-www-form-urlencoded"))
                   :timeout 30)))
    (let ((json (plist-get response :json)))
      (when (alist-get 'error json)
        (error "MCP token request failed: %s"
               (or (alist-get 'error_description json)
                   (alist-get 'error json))))
      (unless (alist-get 'access_token json)
        (error "MCP token endpoint returned no access token (status %s)"
               (plist-get response :status)))
      json)))

(defun shepherd-mcp--refresh (url token)
  "Refresh TOKEN for URL, returning a fresh token plist.
Signals when the server refuses, which means the user has to log in again."
  (let* ((token-url (plist-get token :token-url))
         (refresh (plist-get token :refresh)))
    (unless (and token-url refresh)
      (error "No refresh token stored for %s" url))
    (let* ((json (shepherd-mcp--request-token
                  token-url
                  (shepherd-mcp--form
                   `(("grant_type" . "refresh_token")
                     ("refresh_token" . ,refresh)
                     ("client_id" . ,(plist-get token :client-id))
                     ,@(when-let* ((secret (plist-get token :client-secret)))
                         `(("client_secret" . ,secret)))
                     ;; The refreshed token must be for the same audience,
                     ;; or a server that binds it rejects the result.
                     ,@(when-let* ((aud (plist-get token :resource)))
                         `(("resource" . ,aud)))))))
           (updated (list :access (alist-get 'access_token json)
                          ;; Servers that rotate refresh tokens send a new
                          ;; one; keeping the old one would break the next
                          ;; refresh.
                          :refresh (or (alist-get 'refresh_token json) refresh)
                          :expires (+ (float-time)
                                      (or (alist-get 'expires_in json) 3600))
                          :token-url token-url
                          :client-id (plist-get token :client-id)
                          :client-secret (plist-get token :client-secret)
                          :resource (plist-get token :resource))))
      (shepherd-mcp--store-token url updated)
      updated)))

(defun shepherd-mcp-access-token (url)
  "Return a usable access token for URL, or nil.
Refreshes when the stored token has expired; signals when the server refuses
the refresh, because that is the one case the user must act on."
  (when-let* ((token (shepherd-mcp--token url)))
    (cond
     ((shepherd-mcp--token-fresh-p token) (plist-get token :access))
     ((plist-get token :refresh)
      (plist-get (shepherd-mcp--refresh url token) :access))
     (t nil))))

;;; Login

(defun shepherd-mcp-login (url &optional scope)
  "Authorise shepherd against the MCP server at URL, and store the token.
SCOPE defaults to the server's advertised scopes, or \"mcp\".

The browser is opened on the authorization URL and the redirect is caught on
a loopback listener, so the whole flow happens without leaving Emacs.  omp
cannot do this over ACP, which is why it is here.

Not interactive: `shepherd-mcp-authorize' is the command, and it completes
over the declared remote servers.  Keeping one entry point means the prompt
and its error message live in one place."
  (let* ((resource (or (shepherd-mcp--resource-metadata url)
                       (error "No OAuth metadata at %s" url)))
         (issuer (car (append (alist-get 'authorization_servers resource) nil)))
         (metadata (or (and issuer (shepherd-mcp--authorization-server issuer))
                       (error "No authorization server metadata for %s" url)))
         (auth-endpoint (alist-get 'authorization_endpoint metadata))
         (token-endpoint (alist-get 'token_endpoint metadata))
         (scopes (or scope
                     (string-join (append (alist-get 'scopes_supported resource) nil)
                                  " ")
                     "mcp"))
         (pkce (shepherd-mcp--pkce-pair))
         (verifier (car pkce))
         (challenge (cdr pkce))
         (state (shepherd-mcp--random-string 16))
         (listener (shepherd-mcp--start-listener))
         (redirect-uri (format "http://127.0.0.1:%d/callback" (cdr listener)))
         (client (shepherd-mcp--register-client metadata redirect-uri))
         (client-id (car client))
         (client-secret (cdr client)))
    (unless client-id
      (delete-process (car listener))
      (error "%s requires dynamic client registration but offers none" url))
    (setq shepherd-mcp--listener-state nil)
    (let* ((audience (or (alist-get 'resource resource) url))
           (authorize-url
            (concat auth-endpoint "?"
                    (shepherd-mcp--form
                     `(("response_type" . "code")
                       ("client_id" . ,client-id)
                       ("redirect_uri" . ,redirect-uri)
                       ("code_challenge" . ,challenge)
                       ("code_challenge_method" . "S256")
                       ("state" . ,state)
                       ("scope" . ,scopes)
                       ;; RFC 8707: the token is for this one resource, so a
                       ;; server that binds the audience rejects it without
                       ;; this.  MCP requires it, and the metadata names the
                       ;; canonical value.
                       ("resource" . ,audience))))))
      (message "shepherd: authorising %s in your browser…" url)
      (funcall shepherd-mcp-browser-function authorize-url)
      (let* ((params (shepherd-mcp--await-callback
                      (car listener)
                      (+ (float-time) shepherd-mcp-login-timeout)))
             (code (cdr (assoc "code" params)))
             (returned-state (cdr (assoc "state" params)))
             (failure (cdr (assoc "error" params))))
        (when failure
          (error "MCP authorization was refused: %s"
                 (or (cdr (assoc "error_description" params)) failure)))
        (unless code
          (error "MCP authorization returned no code"))
        ;; The state is what stops a stray local request from injecting a
        ;; code into this flow.
        (unless (equal returned-state state)
          (error "MCP authorization returned a mismatched state"))
        (let* ((json (shepherd-mcp--request-token
                      token-endpoint
                      (shepherd-mcp--form
                       `(("grant_type" . "authorization_code")
                         ("code" . ,code)
                         ("redirect_uri" . ,redirect-uri)
                         ("client_id" . ,client-id)
                         ,@(when client-secret
                             `(("client_secret" . ,client-secret)))
                         ("code_verifier" . ,verifier)
                         ("resource" . ,audience)))))
               (token (list :access (alist-get 'access_token json)
                            :refresh (alist-get 'refresh_token json)
                            :expires (+ (float-time)
                                        (or (alist-get 'expires_in json) 3600))
                            :token-url token-endpoint
                            :client-id client-id
                            :client-secret client-secret
                            :resource audience)))
          (shepherd-mcp--store-token url token)
          (message "shepherd: authorised %s" url)
          token)))))

;;; Authorisation headers

(defun shepherd-mcp-forget (url)
  "Delete the stored token for URL, if there is one.
Returns non-nil when something was removed.  Removing a server's declaration
must also drop its token: otherwise the token file keeps accumulating live
credentials for servers the user believes are gone."
  (when (gethash url shepherd--mcp-tokens)
    (remhash url shepherd--mcp-tokens)
    (shepherd-mcp--save-tokens)
    t))

(defun shepherd-mcp--authorization-header (server)
  "Return the Authorization header value for SERVER, or nil.
A server entry may declare its own `:headers' Authorization, which always
wins: an explicitly configured header is a deliberate choice, and silently
replacing it with a stored token would be surprising."
  (let ((url (plist-get server :url))
        (headers (plist-get server :headers)))
    (unless (assoc-string "Authorization" headers t)
      (when (and (stringp url)
                 (not (equal (or (plist-get server :type) "stdio") "stdio")))
        (when-let* ((token (condition-case err
                               (shepherd-mcp-access-token url)
                             (error
                              ;; A refused refresh means a re-login; do not
                              ;; block the session over it.
                              (message "shepherd: %s" (error-message-string err))
                              nil))))
          (concat "Bearer " token))))))

(provide 'shepherd-mcp)
;;; shepherd-mcp.el ends here