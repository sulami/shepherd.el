;;; shepherd-link.el --- Native transcript link navigation  -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

;; Copyright (C) 2026 Robin Schroer
;; Author: Robin Schroer <git@sulami.xyz>
;; Package-Requires: ((emacs "29.1"))

;;; Commentary:

;; Links keep their original source text.  Buttons add only presentation and
;; destinations; no keymaps or callbacks from Markdown's temp buffer survive.
;; Their sparse keymap leaves TAB folding and Evil motions alone.
;; Tool and diff-header filenames use reported literal paths, without the
;; fragment or percent decoding used for Markdown link destinations.

;;; Code:

(require 'button)
(require 'browse-url)
(require 'url-parse)
(require 'url-util)
(require 'goto-addr)
(require 'cl-lib)
(require 'subr-x)
(require 'markdown-mode)

(defvar shepherd-link-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "RET") #'push-button)
    (define-key map [return] #'push-button)
    (define-key map [mouse-1] #'push-button)
    (define-key map [mouse-2] #'push-button)
    map)
  "Text-button bindings that do not claim folding or movement keys.")

(define-button-type 'shepherd-link
  'face nil)

(defun shepherd-link--fragment (target)
  "Return the decoded fragment of TARGET, or nil when it has none."
  (save-match-data
    (when (string-match "#\\(.*\\)\\'" target)
      (decode-coding-string
       (url-unhex-string (match-string 1 target)) 'utf-8))))

(defun shepherd-link-local-file (target directory)
  "Resolve local TARGET against DIRECTORY, or return nil for a URL/anchor.
Strip fragments and decode percent-encoding only in local paths.  A file:
URI with a host other than localhost is not a local file."
  (let* ((case-fold-search t)
         (path (car (split-string target "#")))
         (file
          (cond
           ((or (string-empty-p path) (string-prefix-p "//" path)
                (string-prefix-p "www." path)) nil)
           ((string-match-p "\\`file:" path)
            (let* ((url (url-generic-parse-url path))
                   (host (url-host url)))
              (when (or (not host) (string-empty-p host)
                        (string-equal (downcase host) "localhost"))
                (url-filename url))))
           ((string-match-p "\\`[[:alpha:]][[:alnum:]+.-]*:" path) nil)
           (t path))))
    (when (and file (not (string-empty-p file)))
      (expand-file-name
       (decode-coding-string (url-unhex-string file) 'utf-8)
       directory))))

(defun shepherd-link--heading-anchors ()
  "Return an ordered (SLUG . POSITION) alist for the Markdown buffer.
Markdown-mode supplies heading syntax and code-block boundaries, but no
anchor-navigation API.  Generate conventional lowercase heading slugs and
number duplicate names; only primitive strings and positions escape."
  (save-excursion
    (save-match-data
      (font-lock-ensure)
      (goto-char (point-min))
      (let (seen anchors)
        (while (re-search-forward markdown-regex-header nil t)
          (let ((position (match-beginning 0))
                (begin (or (match-beginning 5) (match-beginning 1)))
                (end (or (match-end 5) (match-end 1))))
            (unless (save-match-data (markdown-code-block-at-pos position))
              (let ((pos begin) parts)
                ;; Strip delimiters and hidden link destinations using the
                ;; native parser's properties, not another Markdown parser.
                (while (< pos end)
                  (let ((next (min end
                                   (next-single-property-change
                                    pos 'invisible nil end)
                                   (next-single-property-change
                                    pos 'composition nil end))))
                    (unless (or (eq (get-text-property pos 'invisible)
                                    'markdown-markup)
                                (get-text-property pos 'composition))
                      (push (buffer-substring-no-properties pos next) parts))
                    (setq pos next)))
                (let* ((text (replace-regexp-in-string
                              "<[^>]*>" "" (apply #'concat (nreverse parts))))
                       (slug (replace-regexp-in-string
                              "[[:space:]]" "-"
                              (replace-regexp-in-string
                               "[^[:alnum:] _-]" "" (downcase (string-trim text)))))
                       (candidate slug)
                       (index 0))
                  (unless seen (setq seen (make-hash-table :test #'equal)))
                  (while (gethash candidate seen)
                    (setq index (1+ index)
                          candidate (format "%s-%d" slug index)))
                  (puthash candidate t seen)
                  (push (cons candidate position) anchors))))))
        (nreverse anchors)))))

(defun shepherd-link--find-anchor (fragment)
  "Find Markdown heading FRAGMENT in the current buffer, or signal an error."
  (let* ((text (buffer-substring-no-properties (point-min) (point-max)))
         (base (point-min))
         (position
          (with-temp-buffer
            (insert text)
            (delay-mode-hooks (markdown-mode))
            ;; A user's Markdown buffers may show destinations and markup.
            ;; Resolve the same rendered heading names regardless, without
            ;; changing their buffer settings or carrying temporary markers.
            (setq-local markdown-hide-markup t markdown-hide-urls t)
            (when-let* ((offset (cdr (assoc fragment
                                           (shepherd-link--heading-anchors)))))
              (+ base offset -1)))))
    (unless position (user-error "No Markdown heading for #%s" fragment))
    position))

(defun shepherd-link--activate (button)
  "Follow BUTTON's original target using native Emacs navigation."
  (let* ((target (button-get button 'shepherd-target))
         (directory (button-get button 'shepherd-directory))
         (fragment (shepherd-link--fragment target))
         (anchor (button-get button 'shepherd-anchor))
         (file (shepherd-link-local-file target directory)))
    (cond
     ((string-prefix-p "#" target)
      (if (and (markerp anchor) (marker-buffer anchor))
          (progn
            (unless (eq (current-buffer) (marker-buffer anchor))
              (pop-to-buffer (marker-buffer anchor)))
            (goto-char anchor))
        (goto-char (shepherd-link--find-anchor fragment))))
     (file
      (find-file file)
      (when (and fragment (not (string-empty-p fragment)))
        (goto-char (shepherd-link--find-anchor fragment))))
     (t
      (browse-url (if (string-prefix-p "www." target t)
                      (concat "https://" target)
                    target))))))

(defun shepherd-link--button (start end action help &rest properties)
  "Install a native link button from START to END with ACTION and HELP.
PROPERTIES supply its destinations.  Keep source text and existing font
families intact, and prevent subsequent insertions from inheriting the link."
  (when (< start end)
    (let ((inhibit-read-only t))
      (apply #'make-text-button start end
             'type 'shepherd-link
             'action action
             'keymap shepherd-link-map
             'mouse-face 'highlight
             'follow-link t
             'help-echo help
             properties)
      (let ((foreground (face-foreground 'link nil t))
            (underline (face-attribute 'link :underline nil t)))
        (add-face-text-property
         start end
         (append (unless (or (null foreground) (eq foreground 'unspecified))
                   (list :foreground foreground))
                 (list :underline (if (eq underline 'unspecified) t underline)))))
      (add-text-properties start end '(front-sticky nil rear-nonsticky t)))))

(defun shepherd-link-button (start end target directory &optional anchor-marker)
  "Install a link from START to END targeting TARGET relative to DIRECTORY.
ANCHOR-MARKER is an optional real transcript heading marker.  Styling takes
only the link face's colour/underline, preserving existing font families."
  (shepherd-link--button start end #'shepherd-link--activate target
                         'shepherd-target target
                         'shepherd-directory directory
                         'shepherd-anchor anchor-marker))

(defun shepherd-link--activate-file (button)
  "Open BUTTON's literal file, prompting when its label is ambiguous."
  (let* ((paths (button-get button 'shepherd-paths))
         (path (if (cdr paths)
                   (completing-read "Open reported file: " paths nil t)
                 (car paths))))
    (find-file path)))

(defun shepherd-link-file-button (start end paths directory)
  "Install a literal file button from START to END for PATHS in DIRECTORY.
PATHS are reported filenames, not URIs: preserve percent signs and hashes.
Resolve relative paths against DIRECTORY without probing the filesystem.
One unique destination opens directly; ambiguous labels prompt for a path."
  (let (files)
    (dolist (path paths)
      (when (and (stringp path) (not (string-empty-p path)))
        (let ((file (expand-file-name path directory)))
          (unless (member file files) (push file files)))))
    (when files
      (setq files (nreverse files))
      (shepherd-link--button start end #'shepherd-link--activate-file
                             (string-join files "\n")
                             'shepherd-paths files))))

(defun shepherd-link--file-aliases (paths directory)
  "Return a table mapping reported PATHS' aliases to literal files.
DIRECTORY supplies the base for absolute and relative spellings.  Basenames
retain all their destinations rather than arbitrarily picking one file."
  (let ((aliases (make-hash-table :test #'equal)))
    (dolist (path paths)
      (when (and (stringp path) (not (string-empty-p path)))
        (let* ((file (expand-file-name path directory))
               (relative (file-relative-name file directory)))
          (dolist (alias (delete-dups
                         (list path file relative (concat "./" relative)
                               (file-name-nondirectory file))))
            (unless (string-empty-p alias)
              (let ((files (gethash alias aliases)))
                (unless (member file files)
                  (puthash alias (cons file files) aliases))))))))
    (maphash (lambda (alias files)
               (puthash alias (nreverse files) aliases))
             aliases)
    aliases))

(defun shepherd-link--path-character-p (character)
  "Return non-nil when CHARACTER can extend a filename occurrence."
  (and character
       (or (memq (char-syntax character) '(?w ?_))
           (memq character '(?. ?/ ?\\ ?~ ?% ?# ?+ ?- ?@ ?$ ?=)))))

(defun shepherd-link--file-boundaries-p (start end)
  "Return non-nil for a complete filename between START and END.
Permit punctuation, a sentence-final period and the hashline suffix in
`[file.el#ABCD]', but reject suffix matches inside unrelated paths."
  (and (not (shepherd-link--path-character-p (char-before start)))
       (let ((after (char-after end)))
         (or (not (shepherd-link--path-character-p after))
             (and (eq after ?.)
                  (not (shepherd-link--path-character-p (char-after (1+ end)))))
             (and (eq after ?#) (eq (char-before start) ?\[)
                  (save-excursion
                    (goto-char end)
                    (looking-at "#[[:xdigit:]]\\{4\\}\\]")))))))

(defun shepherd-link-files (start end paths directory)
  "Buttonize reported PATHS' occurrences between START and END.
Recognize full, relative and basename spellings, matching longer names first.
Resolve literal destinations against DIRECTORY, prompting for ambiguous
basenames.  Leave source text, existing buttons, images and URLs untouched."
  (let* ((directory (file-name-as-directory
                     (expand-file-name (or directory default-directory))))
         (aliases (shepherd-link--file-aliases paths directory))
         (names (hash-table-keys aliases)))
    (when names
      (save-excursion
        (save-match-data
          (let ((case-fold-search nil)
                (regexp (mapconcat #'regexp-quote
                                   (sort names (lambda (a b)
                                                 (> (length a) (length b))))
                                   "\\|"))
                urls)
            ;; Scan URL spans once, even if bare-URL buttons are installed later.
            (goto-char start)
            (let ((case-fold-search t))
              (while (re-search-forward
                      (if (boundp 'browse-url-button-regexp)
                          browse-url-button-regexp
                        goto-address-url-regexp)
                      end t)
                (push (cons (match-beginning 0) (match-end 0)) urls)))
            (setq urls (nreverse urls))
            (goto-char start)
            (while (re-search-forward regexp end t)
              (let ((begin (match-beginning 0))
                    (finish (match-end 0))
                    (files (gethash (match-string-no-properties 0) aliases)))
                (while (and urls (<= (cdar urls) begin))
                  (setq urls (cdr urls)))
                (unless (or (and urls (< (caar urls) finish))
                            (not (shepherd-link--file-boundaries-p begin finish))
                            (text-property-not-all begin finish 'button nil)
                            (text-property-not-all begin finish 'display nil)
                            (text-property-not-all begin finish 'shepherd-image nil)
                            (cl-some (lambda (overlay)
                                       (or (overlay-get overlay 'button)
                                           (overlay-get overlay 'display)))
                                     (overlays-in begin finish)))
                  (shepherd-link-file-button begin finish files directory))))))))))

(defun shepherd--buttonize-plain-links (start end directory)
  "Activate visible bare URLs between START and END relative to DIRECTORY.
Use Emacs URL recognition, without interpreting or concealing tool syntax.
Existing buttons, Markdown destination substitutions and images are skipped."
  (save-excursion
    (goto-char start)
    (let ((case-fold-search t)
          (regexp (if (boundp 'browse-url-button-regexp)
                      browse-url-button-regexp
                    goto-address-url-regexp)))
      (while (re-search-forward regexp end t)
        (let ((begin (match-beginning 0))
              (finish (match-end 0))
              (target (match-string-no-properties 0)))
          (unless (or (text-property-not-all begin finish 'button nil)
                      (text-property-not-all begin finish 'display nil)
                      (text-property-not-all begin finish 'shepherd-image nil))
            (shepherd-link-button begin finish target directory)))))))

(defun shepherd-follow-link-at-point ()
  "Activate the link or image button at point.
Native Evil RET already follows buttons and otherwise keeps its movement;
this explicit command is also available under the transcript C-c prefix."
  (interactive)
  (let ((button (button-at (point))))
    (unless button (user-error "No link at point"))
    (button-activate button)))

(provide 'shepherd-link)
;;; shepherd-link.el ends here
