;;; shepherd-image.el --- Native transcript images  -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

;; Copyright (C) 2026 Robin Schroer

;; Author: Robin Schroer <git@sulami.xyz>
;; Keywords: tools, multimedia
;; Package-Requires: ((emacs "29.1"))

;; This file is not part of GNU Emacs.

;;; Commentary:

;; Image bytes and native descriptors belong to the transcript model, not
;; to a view buffer.  Rendering may read local files and data URIs, but an
;; HTTP image is fetched only when its load button is activated.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'button)
(require 'image)
(require 'image-mode)
(require 'url)
(require 'url-http)
(require 'url-util)
(require 'shepherd-core)
(require 'shepherd-link)

(defvar url-http-response-status)
(defvar url-callback-function)
(defvar url-callback-arguments)

;; This C API is absent from terminal-only builds; its caller requires a
;; graphical frame with image support.
(declare-function image-size "image.c" (spec &optional pixels frame))

(declare-function shepherd-view-refresh "shepherd-transcript" (session &optional block))

(defcustom shepherd-image-request-timeout 30
  "Seconds before an explicitly loaded remote image request is abandoned."
  :type 'number
  :group 'shepherd)

(defun shepherd-image--fail (image message)
  "Record MESSAGE as IMAGE's error without losing its source URI."
  (setf (shepherd-image-state image) 'error
        (shepherd-image-error image) message
        (shepherd-image-native image) nil))

(defun shepherd-image--set-data (image data &optional mime-type)
  "Retain unibyte DATA and optional MIME-TYPE in IMAGE."
  (when (zerop (length data))
    (error "Empty image data"))
  (setf (shepherd-image-data image) (encode-coding-string data 'raw-text t)
        (shepherd-image-mime-type image)
        (or mime-type (shepherd-image-mime-type image))
        (shepherd-image-state image) 'ready
        (shepherd-image-error image) nil
        (shepherd-image-native image) nil))

(defun shepherd-image--http-p (uri)
  "Return non-nil when URI names an HTTP or HTTPS resource."
  (and (stringp uri)
       (let ((case-fold-search t))
         (string-match-p "\\`https?://" uri))))

(defun shepherd-image--read-data-uri (image uri)
  "Decode URI once into IMAGE, preserving its image MIME type."
  (let ((case-fold-search t))
    (unless (string-match "\\`data:\\([^,]*\\)," uri)
      (error "Malformed image data URI"))
    (let* ((metadata (match-string 1 uri))
           (payload (substring uri (match-end 0)))
           (mime-type (car (split-string metadata ";")))
           (base64-p (string-match-p ";base64\\'" metadata)))
      (unless (string-prefix-p "image/" (downcase mime-type))
        (error "Data URI is not an image (%s)" mime-type))
      (setq payload (url-unhex-string (encode-coding-string payload 'utf-8) t))
      (shepherd-image--set-data
       image (if base64-p (base64-decode-string payload) payload) mime-type))))

(defun shepherd-image--prepare (image)
  "Load IMAGE's local bytes, but never retrieve a remote URI."
  (unless (memq (shepherd-image-state image) '(loading ready error))
    (condition-case err
        (let ((uri (shepherd-image-uri image)))
          (cond
           ((shepherd-image-data image)
            (shepherd-image--set-data image (shepherd-image-data image)))
           ((not (stringp uri)) (error "Image has no data or URI"))
           ((shepherd-image--http-p uri) nil)
           ((string-prefix-p "data:" (downcase uri))
            (shepherd-image--read-data-uri image uri))
           (t
            (let ((file (shepherd-link-local-file
                         uri (shepherd-image-directory image))))
              (unless file
                (error "Unsupported image URI: %s" uri))
              (when (file-remote-p file)
                (error "Remote file images cannot be loaded automatically"))
              (with-temp-buffer
                (set-buffer-multibyte nil)
                (insert-file-contents-literally file)
                (shepherd-image--set-data image (buffer-string)))))))
      (error (shepherd-image--fail image (error-message-string err))))))

(defun shepherd-image--window ()
  "Return a window actually displaying the current transcript, if any."
  (if (eq (window-buffer (selected-window)) (current-buffer))
      (selected-window)
    (get-buffer-window (current-buffer) t)))

(defun shepherd-image--native (image &optional columns)
  "Return IMAGE's bounded native descriptor on a graphical target frame.
COLUMNS further bounds an atomic table-cell preview.  Cached bytes and the
unbounded descriptor survive transcript folding and buffer destruction."
  (let* ((window (shepherd-image--window))
         (frame (if window (window-frame window) (selected-frame))))
    (when (and (eq (shepherd-image-state image) 'ready)
               (display-graphic-p frame)
               (display-images-p frame))
      (condition-case err
          (let* ((width (max 1 (min 800
                                   (if columns (* columns (frame-char-width frame)) 800)
                                   (- (if window
                                          (window-body-width window t)
                                        (frame-pixel-width frame))
                                      24))))
                 (height (max 1 (min 600 (/ (if window
                                               (window-body-height window t)
                                             (frame-pixel-height frame))
                                           2))))
                 (native (shepherd-image-native image)))
            (unless native
              ;; No external converters or temporary files: only native
              ;; Emacs image decoders consume the retained model bytes.
              (let ((image-use-external-converter nil))
                (with-selected-frame frame
                  (setq native (create-image (shepherd-image-data image)
                                             nil t :scale 1
                                             :max-width width
                                             :max-height height))))
              (unless native
                (error "Image format is unknown or its native decoder is unavailable")))
            ;; Each reference has its own display spec: cell bounds must not
            ;; resize other occurrences of the same cached URI.
            (setf (shepherd-image-native image) native)
            (setq native (copy-tree native))
            (setf (image-property native :max-width) width
                  (image-property native :max-height) height)
            (let ((size (image-size native t frame)))
              (unless (and (consp size) (> (car size) 0) (> (cdr size) 0))
                (error "Native decoder could not read image dimensions")))
            native)
        (error
         (shepherd-image--fail image (error-message-string err))
         nil)))))

(defun shepherd-image--label (image label native)
  "Return an honest readable LABEL for IMAGE and its NATIVE preview."
  (let ((name (if (and (stringp label) (not (string-empty-p label)))
                  label "Image")))
    (format "[%s%s]" name
            (pcase (shepherd-image-state image)
              ('new " — load image")
              ('loading " — loading")
              ('error (format " — error: %s%s" (shepherd-image-error image)
                              (if (shepherd-image--http-p (shepherd-image-uri image))
                                  " — retry" "")))
              ('ready (if native "" " — graphical preview unavailable"))
              (_ " — unavailable")))))

(defun shepherd-image--refresh (session block)
  "Refresh SESSION's views only while BLOCK still belongs to its model."
  (when (memq block (shepherd-session-blocks session))
    (shepherd-view-refresh session block)))

(defun shepherd-image--kill-response (response &optional cancel)
  "Release RESPONSE, disabling native retries when CANCEL is non-nil."
  (when (buffer-live-p response)
    (when cancel
      (when-let* ((process (get-buffer-process response)))
        ;; The HTTP sentinel retries headerless responses on disconnect.
        (set-process-sentinel process #'ignore)
        (delete-process process)))
    (when (buffer-live-p response)
      (with-current-buffer response
        (let ((kill-buffer-query-functions nil))
          (kill-buffer response))))))

(defun shepherd-image--dispose-request (request &optional cancel)
  "Release REQUEST's timer and response buffer.
CANCEL also closes a pending connection.  Successful retrieval must not
close a healthy keep-alive connection shared with other URL requests."
  (when (cdr request)
    (cancel-timer (cdr request))
    (setcdr request nil))
  (let ((response (car request)))
    (setcar request nil)
    (when cancel
      ;; Redirects and authentication can replace the original buffer, and
      ;; URL GC can destroy its redirect chain.  Callback arguments retain
      ;; this request's identity in every replacement buffer.
      (dolist (buffer (buffer-list))
        (when (and (local-variable-p 'url-callback-function buffer)
                   (eq (buffer-local-value 'url-callback-function buffer)
                       #'shepherd-image--retrieved)
                   (memq request (buffer-local-value 'url-callback-arguments buffer)))
          (shepherd-image--kill-response buffer t))))
    (shepherd-image--kill-response response cancel)))

(defun shepherd-image--timeout (image session block request)
  "Abandon REQUEST only while it still belongs to IMAGE."
  (when (eq request (shepherd-image-request image))
    ;; Invalidate before closing: cancellation can invoke the URL callback.
    (setf (shepherd-image-request image) nil)
    (shepherd-image--dispose-request request t)
    (shepherd-image--fail image "Image request timed out")
    (shepherd-image--refresh session block)))

(defun shepherd-image--retrieved (status image session block request)
  "Retain IMAGE's current REQUEST response, then refresh SESSION's BLOCK.
STATUS is the asynchronous `url-retrieve' callback status.  Late responses
cannot change a retried image.  Closed transcript views still retain bytes."
  (let ((response (current-buffer))
        (active (eq request (shepherd-image-request image))))
    (unwind-protect
        (when active
          (condition-case err
              (progn
                (when-let* ((problem (plist-get status :error)))
                  (error "Image request failed: %s" problem))
                (unless (and (integerp url-http-response-status)
                             (<= 200 url-http-response-status)
                             (< url-http-response-status 300))
                  (error "Image request returned HTTP %s"
                         (or url-http-response-status "unknown status")))
                (goto-char (point-min))
                (unless (re-search-forward "\r?\n\r?\n" nil t)
                  (error "Image response has no header boundary"))
                (let ((body (point))
                      (case-fold-search t)
                      mime-type)
                  (save-excursion
                    (goto-char (point-min))
                    (when (re-search-forward
                           "^Content-Type:[ \t]*\\([^;\r\n]+\\)" body t)
                      (setq mime-type (string-trim (match-string-no-properties 1)))))
                  (shepherd-image--set-data
                   image (buffer-substring-no-properties body (point-max)) mime-type)))
            (error (shepherd-image--fail image (error-message-string err)))))
      (when active
        (setf (shepherd-image-request image) nil))
      (shepherd-image--dispose-request request)
      (when (buffer-live-p response)
        (kill-buffer response)))
    (when active
      (shepherd-image--refresh session block))))

(defun shepherd-image--load (image session block)
  "Explicitly retrieve or retry IMAGE's HTTP URI for SESSION's BLOCK."
  (when (and (memq (shepherd-image-state image) '(new error))
             (not (shepherd-image-request image))
             (shepherd-image--http-p (shepherd-image-uri image)))
    (let ((request (cons nil nil)))
      (setf (shepherd-image-state image) 'loading
            (shepherd-image-error image) nil
            (shepherd-image-data image) nil
            (shepherd-image-native image) nil
            (shepherd-image-request image) request)
      (shepherd-image--refresh session block)
      (condition-case err
          (let ((url-request-method "GET")
                (url-request-data nil)
                (url-request-extra-headers nil))
            (setcdr request (run-at-time shepherd-image-request-timeout nil
                                         #'shepherd-image--timeout
                                         image session block request))
            (let ((response (url-retrieve (shepherd-image-uri image)
                                          #'shepherd-image--retrieved
                                          (list image session block request) t t)))
              (setcar request response)
              (if (eq request (shepherd-image-request image))
                  (unless (buffer-live-p response)
                    (error "Image request could not be started"))
                ;; A cached callback or timeout may finish before retrieval returns.
                (shepherd-image--dispose-request request t))))
        (error
         (when (eq request (shepherd-image-request image))
           (setf (shepherd-image-request image) nil)
           (shepherd-image--dispose-request request t)
           (shepherd-image--fail image (error-message-string err))
           (shepherd-image--refresh session block)))))))

(defun shepherd-image--open (image)
  "Open IMAGE's retained full-size bytes in native `image-mode'."
  (unless (display-images-p)
    (user-error "This display cannot show images"))
  (unless (shepherd-image-data image)
    (user-error "Image data is not loaded"))
  (let ((buffer (generate-new-buffer "*Shepherd image*")))
    (condition-case err
        (progn
          (pop-to-buffer buffer)
          (set-buffer-multibyte nil)
          (insert (shepherd-image-data image))
          (let ((image-auto-resize nil)
                (image-use-external-converter nil))
            (image-mode))
          (setq buffer-read-only t)
          (set-buffer-modified-p nil))
      (error
       (kill-buffer buffer)
       (signal (car err) (cdr err))))))

(defun shepherd-image--decorate (image session block start end label native reference)
  "Decorate START to END for IMAGE in SESSION's BLOCK.
LABEL remains readable without a NATIVE preview.  REFERENCE means the
region contains Markdown source whose characters must not be replaced."
  ;; Applying one display object over the entire syntax region replaces
  ;; the region with one preview, including for an empty Markdown alt.
  (add-text-properties
   start end
   (list 'shepherd-image image
         'display (or native (and reference label))
         'rear-nonsticky t))
  (cond
   ((and (memq (shepherd-image-state image) '(new error))
         (shepherd-image--http-p (shepherd-image-uri image)))
    (make-text-button
     start end 'action (lambda (_button) (shepherd-image--load image session block))
     'keymap shepherd-link-map
     'follow-link t 'help-echo (if (eq (shepherd-image-state image) 'error)
                                 "Retry loading this remote image"
                               "Load this remote image into the transcript")
     'face 'link 'rear-nonsticky t))
   ((and (eq (shepherd-image-state image) 'ready) native)
    (make-text-button
     start end 'action (lambda (_button) (shepherd-image--open image))
     'keymap shepherd-link-map
     'follow-link t 'help-echo "Open full-size image"
     'face '(:underline nil) 'rear-nonsticky t))))

(defun shepherd-image-insert (image session block &optional label)
  "Insert IMAGE for SESSION's BLOCK, with an optional readable LABEL.
Remote images are represented by an explicit load button.  Native
preview properties never extend into text subsequently inserted."
  (unless (shepherd-image-directory image)
    (setf (shepherd-image-directory image) (shepherd-session-cwd session)))
  (shepherd-image--prepare image)
  (let* ((native (shepherd-image--native image))
         (text (shepherd-image--label image label native))
         (start (point)))
    (insert text)
    (shepherd-image--decorate image session block start (point) text native nil)))

(defun shepherd-image-apply-reference (session block start end target alt &optional columns)
  "Display TARGET's image over Markdown START to END in SESSION's BLOCK.
ALT supplies a readable label; COLUMNS caps a table-cell preview/control.
Source characters remain intact, and BLOCK caches bytes across rebuilds."
  (when (< start end)
    (let* ((cache (or (shepherd-block-image-cache block)
                      (setf (shepherd-block-image-cache block)
                            (make-hash-table :test #'equal))))
           (image (or (gethash target cache)
                      (puthash target
                               (shepherd-image--create
                                :uri target :directory (shepherd-session-cwd session)
                                :state 'new)
                               cache))))
      (shepherd-image--prepare image)
      (let* ((native (shepherd-image--native image columns))
             (label (shepherd-image--label
                     image (if (and (stringp alt) (not (string-empty-p alt)))
                               (concat "Image: " alt) "Image")
                     native)))
        (when columns
          (setq label (truncate-string-to-width label columns nil nil
                                                (if (> columns 1) "…" ""))))
        (shepherd-image--decorate
         image session block start end label native t)))))

(provide 'shepherd-image)
;;; shepherd-image.el ends here
