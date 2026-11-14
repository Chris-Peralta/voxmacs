;;; voxmacs.el --- Voice editing with hats -*- lexical-binding: t -*-

;; SPDX-License-Identifier: AGPL-3.0-or-later
;; Version: 0.0.0
;; Package-Requires: ((emacs "30.1") (hatty "2.2.0") (cursorfree "1.1.0") (multiple-cursors "1.4.0"))
;; URL: https://github.com/voxmacs/voxmacs

;;; Commentary:

;; Speak commands such as "chuck blue air" to edit tokens marked with
;; hatty hats.  See README.md.

;;; Code:

(require 'voxmacs-grammar)
(require 'voxmacs-hats)
(require 'voxmacs-actions)
(require 'voxmacs-edits)
(require 'voxmacs-controls)
(require 'voxmacs-process)
(require 'voxmacs-install)
(require 'voxmacs-record)
(require 'voxmacs-heard)
(require 'voxmacs-help)
(require 'voxmacs-tutorial)

;;;###autoload
(defun voxmacs-run-command (text)
  "Run command TEXT as if it had been spoken.  Called from Lisp, run it
now, as a phrase answering a running command's prompt does."
  (interactive "sVoxmacs command: ")
  (if (called-interactively-p 'any)
      (voxmacs--say-later text)
    (voxmacs--execute-now text)))

(defun voxmacs--mode-line ()
  (pcase (voxmacs-status)
    ('off " Vox:off")
    ('starting " Vox:...")
    ('asleep " Vox:asleep")
    ('awake (propertize (pcase voxmacs-speech-mode
                          ('dictation " Vox:DICTATE")
                          ('mixed " Vox:MIXED")
                          (_ " Vox:AWAKE"))
                        'face 'warning))))

;;;###autoload
(define-minor-mode voxmacs-mode
  "Show hats everywhere and the voice state in the mode line."
  :global t
  :lighter (:eval (voxmacs--mode-line))
  (if voxmacs-mode
      (progn
        (voxmacs-hats-apply-styles)
        (voxmacs-load-macros)
        (global-hatty-mode 1)
        (add-hook 'voxmacs-state-change-functions #'voxmacs--on-state-change)
        (voxmacs-commands--events-mode 1)
        (when voxmacs-commands--table (voxmacs-commands-refresh))
        (add-hook 'after-load-functions #'voxmacs-commands--after-load)
        (add-hook 'kill-emacs-hook #'voxmacs--before-exit)
        (add-hook 'post-command-hook #'voxmacs--after-command))
    (voxmacs-off)
    (global-hatty-mode -1)
    (voxmacs-hats-restore-styles)
    (remove-hook 'voxmacs-state-change-functions #'voxmacs--on-state-change)
    (voxmacs-commands--events-mode -1)
    (remove-hook 'after-load-functions #'voxmacs-commands--after-load)
    (remove-hook 'kill-emacs-hook #'voxmacs--before-exit)
    (remove-hook 'post-command-hook #'voxmacs--after-command)))

;;;###autoload
(defun voxmacs-on ()
  "Start listening: run the helper and accept commands."
  (interactive)
  (unless voxmacs-mode (voxmacs-mode 1))
  (unless (voxmacs-running-p)
    (voxmacs--start)))

(defun voxmacs-off ()
  "Stop the helper and close the microphone."
  (interactive)
  (voxmacs--stop))

(defun voxmacs--before-exit ()
  "Take the hats off the screen, then let the helper close the microphone.
Quitting with a screen full of hat images, as in the tutorial, has frozen
the display."
  (when global-hatty-mode
    (global-hatty-mode -1)
    (clear-image-cache t)
    (redisplay t))
  (voxmacs--stop))

(defun voxmacs-sleep ()
  "Stop acting on commands until the wake phrase, like saying \"sleep now\"."
  (interactive)
  (voxmacs-set-state 'asleep))

(defun voxmacs-wake ()
  "Act on commands again, like saying the wake phrase."
  (interactive)
  (voxmacs-set-state 'awake))

(provide 'voxmacs)
;;; voxmacs.el ends here
