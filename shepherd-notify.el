;;; shepherd-notify.el --- Announce finished turns and pending questions  -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

;; Copyright (C) 2026 Robin Schroer

;; Author: Robin Schroer <git@sulami.xyz>
;; Keywords: tools

;; This file is not part of GNU Emacs.

;;; Commentary:

;; A sound and an echo-area message when a turn finishes or first needs an
;; answer while the user is looking elsewhere. No desktop notifications.
;;
;; The gate matters more than the sound.  `is-window-active' is window focus
;; and says nothing about which buffer is on screen, so a second Emacs frame
;; with the transcript in it would count as "active" while the user is
;; reading something else entirely.  What we want is "is this session's
;; transcript visible in a selected window, in a frame with focus" -- if it
;; is, the answer is already on screen and a sound would just be noise.
;;
;; Playback goes through a player subprocess rather than Emacs's own audio,
;; which many builds are compiled without.
;; `afplay' on macOS, `paplay' or `pw-play' under PipeWire, `aplay' on plain
;; ALSA: all of them are one process per sound, and the spawn is
;; milliseconds, so a turn never waits on it.  The system's player handles
;; its own sound formats without adding audio support to Emacs.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'warnings)
(require 'shepherd-core)

(defgroup shepherd nil
  "Run and observe ACP agent sessions from Emacs."
  :group 'tools
  :prefix "shepherd-")

(defcustom shepherd-finish-sound t
  "Sound for a background session that finishes a turn or needs an answer.
Either a file name, or t for `shepherd-default-sound'.  Nil disables it."
  :type '(choice (const :tag "No sound" nil)
                 (const :tag "System sound" t)
                 file))

(defcustom shepherd-default-sound
  (cond ((file-exists-p "/System/Library/Sounds/Glass.aiff")
         "/System/Library/Sounds/Glass.aiff")
        ((file-exists-p "/usr/share/sounds/freedesktop/stereo/complete.oga")
         "/usr/share/sounds/freedesktop/stereo/complete.oga")
        (t nil))
  "Sound used when `shepherd-finish-sound' is t.
Defaults to whatever this machine actually has -- the macOS system sound,
then the freedesktop one -- or nil when neither exists, so a platform with
no known sound file stays quiet instead of warning about a path that was
never going to work."
  :type '(choice (const :tag "No system sound" nil) file))

(defcustom shepherd-sound-player nil
  "Command used to play `shepherd-finish-sound', as a list of strings.
The sound file is appended as the last argument, so the command must take
one.  Nil means pick a player from `shepherd-sound-players'."
  :type '(choice (const :tag "Choose automatically" nil)
                 (repeat string)))

(defconst shepherd-sound-players
  '(("/usr/bin/afplay")
    ("afplay")
    ("paplay")
    ("pw-play")
    ("aplay")
    ("ffplay" "-nodisp" "-autoexit" "-loglevel" "quiet")
    ("play" "-q"))
  "Players tried in order when `shepherd-sound-player' is nil.
`afplay' is macOS, where it ships with the system; the rest cover PipeWire,
PulseAudio and plain ALSA, and `ffplay' is the fallback on a machine with
neither.  Each is spawned with the sound file as its final argument.")

(defun shepherd--sound-player (&optional file)
  "Return a compatible installed player command for FILE, or nil.
FILE defaults to the configured finish sound.
An explicitly configured `shepherd-sound-player' is returned unchecked: it is
a deliberate setting, and reporting a missing binary on a path the user
typed is more useful than silently falling back to a different player.
Automatic `aplay' selection is limited to its PCM file formats; it cannot
decode the freedesktop theme's Ogg sound."
  (or shepherd-sound-player
      (let ((file (or file (if (eq shepherd-finish-sound t)
                              shepherd-default-sound
                            shepherd-finish-sound))))
        (cl-find-if
         (lambda (command)
           (and (executable-find (car command))
                (or (not (equal (car command) "aplay"))
                    (null file)
                    (member (downcase (or (file-name-extension file) ""))
                            '("wav" "wave" "au" "snd" "voc")))))
         shepherd-sound-players))))

(defun shepherd-sound-available-p ()
  "Return non-nil when a finish sound can actually be played.
True when an installed player can handle the configured sound format.
An explicitly configured command is trusted.  Emacs's own audio support is
deliberately not consulted: this plays through a subprocess precisely so
that a build without it still has a sound."
  (let ((player (shepherd--sound-player)))
    (and player
         (executable-find (car player))
         t)))

(defvar shepherd--sound-warned nil
  "Non-nil once a real sound problem has been reported.
Gates the warning only, never the attempt: a wrong `shepherd-finish-sound'
path is fixable mid-session, so the check stays honest and playback resumes
once the setting is corrected.")

(defun shepherd--play-sound-file (file)
  "Play FILE with the configured player, without waiting for it.
Returns non-nil when the player was started.

The process is not waited on and its output is discarded: a sound lasts
seconds and must never hold up a turn, and a player that fails to open the
audio device has nothing to say that the transcript should carry.  Reaping
is left to Emacs's own process handling, which notices the exit on the next
redisplay."
  (let ((player (shepherd--sound-player file)))
    (when player
      (condition-case err
          (progn
            (make-process
             :name "shepherd-sound"
             :buffer nil
             :command (append player (list file))
             :connection-type 'pipe
             :noquery t
             ;; No output is read from either stream, so a chatty player
             ;; cannot grow a buffer nobody looks at.
             :coding 'utf-8-unix
             :stderr nil)
            t)
        (error
         (shepherd--warn-sound-once
          (format "Could not play %s: %s" file (error-message-string err)))
         nil)))))

(defun shepherd--warn-sound-once (message)
  "Report MESSAGE about a fixable sound problem, once per session.
One diagnostic is useful; the same one at every turn boundary is noise."
  (unless shepherd--sound-warned
    (setq shepherd--sound-warned t)
    (display-warning 'shepherd
                     (concat message
                             "  (Set `shepherd-finish-sound' to nil to stop trying.)")
                     :warning)))

;;;###autoload
(defun shepherd-report-sound ()
  "Say what this Emacs will do about the finish sound."
  (interactive)
  (let* ((player (shepherd--sound-player))
         (file (if (eq shepherd-finish-sound t)
                   shepherd-default-sound
                 shepherd-finish-sound)))
    (message "Shepherd: %s"
             (cond
              ((null shepherd-finish-sound) "the finish sound is disabled")
              ((null file) "no default sound exists on this system")
              ((null player) "no compatible sound player is installed")
              ((not (executable-find (car player)))
               (format "player %s is not installed" (car player)))
              ((not (file-exists-p file))
               (format "%s is missing" file))
              (t (format "will play %s with %s"
                         file (string-join player " ")))))))

(defun shepherd-maybe-play-finish-sound (session)
  "Play the finish sound for SESSION unless it is already on screen.
Nothing is played when the setting is off, when there is no sound file for
this platform, or when the transcript is the focused window -- in that last
case the answer is already visible and a sound would only be noise."
  (when (and shepherd-finish-sound
             (not (shepherd-session-visible-p session)))
    (let ((file (if (eq shepherd-finish-sound t)
                    shepherd-default-sound
                  shepherd-finish-sound)))
      (cond
       ;; Nothing to play and nothing the user was told to expect.
       ((null file) nil)
       ((not (file-exists-p file))
        (shepherd--warn-sound-once
         (format "Shepherd's finish sound %s does not exist." file)))
       (t (shepherd--play-sound-file file))))))

(defun shepherd-maybe-message-finish (session)
  "Name SESSION in the echo area when its turn finishes out of sight.
This uses the same visibility gate as the finish sound, but also announces
completion when sound is disabled or unavailable."
  (unless (shepherd-session-visible-p session)
    (message "Shepherd: %s finished" (shepherd-session-label session))))

(defun shepherd--play-question-sound (session)
  ;; A missing sound should be logged without popping up a warnings window
  ;; over the user's work while the agent waits in the background.
  (let ((warning-suppress-types (cons '(shepherd) warning-suppress-types)))
    (shepherd-maybe-play-finish-sound session)))

(defun shepherd--message-question-waiting (session)
  "Name SESSION in the echo area when it needs an answer out of sight."
  (unless (shepherd-session-visible-p session)
    (message "Shepherd: %s is waiting for an answer" (shepherd-session-label session))))

;; Hooks are prepended: report sound problems before naming the session.
(add-hook 'shepherd-turn-finished-hook #'shepherd-maybe-message-finish)
(add-hook 'shepherd-turn-finished-hook #'shepherd-maybe-play-finish-sound)
(add-hook 'shepherd-question-waiting-hook #'shepherd--message-question-waiting)
(add-hook 'shepherd-question-waiting-hook #'shepherd--play-question-sound)

(provide 'shepherd-notify)
;;; shepherd-notify.el ends here
