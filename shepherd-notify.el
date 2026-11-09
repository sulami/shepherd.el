;;; shepherd-notify.el --- Tell the user a turn ended  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Robin Schroer

;; Author: Robin Schroer <git@sulami.xyz>
;; Keywords: tools

;; This file is not part of GNU Emacs.

;;; Commentary:

;; A sound when a turn finishes while the user is looking somewhere else.
;; Sound only: no banners, no desktop notifications.
;;
;; The gate matters more than the sound.  `is-window-active' is window focus
;; and says nothing about which buffer is on screen, so a second Emacs frame
;; with the transcript in it would count as "active" while the user is
;; reading something else entirely.  What we want is "is this session's
;; transcript visible in a selected window, in a frame with focus" -- if it
;; is, the answer is already on screen and a sound would just be noise.

;;; Code:

(require 'cl-lib)
(require 'shepherd-core)

(defgroup shepherd nil
  "Run and observe omp sessions from Emacs."
  :group 'tools
  :prefix "shepherd-")

(defcustom shepherd-finish-sound t
  "Sound played when a turn finishes out of sight.
Either a file name for `play-sound-file', or t for `shepherd-default-sound'.
Nil disables it."
  :type '(choice (const :tag "No sound" nil)
                 (const :tag "System sound" t)
                 file))

(defcustom shepherd-default-sound "/System/Library/Sounds/Glass.aiff"
  "Sound used when `shepherd-finish-sound' is t."
  :type 'file)

(defun shepherd--session-visible-p (session)
  "Return non-nil when SESSION's transcript is visible and focused.
True only if some window shows the buffer, that window is selected, and
its frame has focus -- so an unfocused frame, or a focused frame showing
another buffer, both count as \"not looking at it\"."
  (let ((buffer (shepherd-session-buffer session)))
    (and (buffer-live-p buffer)
         (cl-some (lambda (window)
                    (and (eq (window-buffer window) buffer)
                         (eq window (frame-selected-window (window-frame window)))
                         (frame-focus-state (window-frame window))))
                  (get-buffer-window-list buffer nil t)))))

(defun shepherd-maybe-play-finish-sound (session)
  "Play the finish sound for SESSION unless it is already on screen."
  (when (and shepherd-finish-sound
             (not (shepherd--session-visible-p session)))
    (let ((file (if (eq shepherd-finish-sound t)
                    shepherd-default-sound
                  shepherd-finish-sound)))
      (condition-case err
          (play-sound-file file)
        (error
         ;; A missing sound file must not break the turn-end path; say so once
         ;; rather than on every turn.
         (display-warning 'shepherd
                          (format "Could not play %s: %s" file (cadr err))
                          :error))))))

(add-hook 'shepherd-turn-finished-hook #'shepherd-maybe-play-finish-sound)

(provide 'shepherd-notify)
;;; shepherd-notify.el ends here
