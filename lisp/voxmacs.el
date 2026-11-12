;;; voxmacs.el --- Voice editing with hats -*- lexical-binding: t -*-

;; SPDX-License-Identifier: AGPL-3.0-or-later
;; Version: 0.0.0
;; Package-Requires: ((emacs "29.1") (hatty "2.2.0") (cursorfree "1.1.0") (multiple-cursors "1.4.0"))
;; URL: https://github.com/voxmacs/voxmacs

;;; Commentary:

;; Speak commands such as "chuck blue air" to edit tokens marked with
;; hatty hats.  See README.md.

;;; Code:

(require 'voxmacs-grammar)
(require 'voxmacs-hats)
(require 'voxmacs-actions)
(require 'voxmacs-process)
(require 'voxmacs-install)
(require 'voxmacs-record)
(require 'voxmacs-tutorial)

;;;###autoload
(defun voxmacs-run-command (text)
  "Run command TEXT as if it had been spoken."
  (interactive "sVoxmacs command: ")
  (voxmacs-execute text))

(defvar voxmacs--saved-hatty-shapes nil)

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
        ;; Commands name colors, not shapes, so only plain hats are reachable.
        (setq voxmacs--saved-hatty-shapes hatty-shapes
              hatty-shapes (list (assq 'default hatty-shapes)))
        (global-hatty-mode 1)
        (add-hook 'voxmacs-state-change-functions #'voxmacs--on-state-change)
        (add-hook 'window-buffer-change-functions #'voxmacs--on-buffer-change)
        (add-hook 'window-selection-change-functions #'voxmacs--on-buffer-change))
    (voxmacs-off)
    (global-hatty-mode -1)
    (when voxmacs--saved-hatty-shapes
      (setq hatty-shapes voxmacs--saved-hatty-shapes))
    (remove-hook 'voxmacs-state-change-functions #'voxmacs--on-state-change)
    (remove-hook 'window-buffer-change-functions #'voxmacs--on-buffer-change)
    (remove-hook 'window-selection-change-functions #'voxmacs--on-buffer-change)))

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

(add-hook 'kill-emacs-hook #'voxmacs--before-exit)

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
