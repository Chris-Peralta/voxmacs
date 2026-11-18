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
(require 'voxmacs-git)
(require 'voxmacs-debug)
(require 'voxmacs-snippets)
(require 'voxmacs-process)
(require 'voxmacs-install)
(require 'voxmacs-record)
(require 'voxmacs-heard)
(require 'voxmacs-help)
(require 'voxmacs-tutorial)

;;;###autoload
(defun voxmacs-run-command (text)
  "Run command TEXT as if it had been spoken.  Called from Lisp, run it
now, as a phrase answering a running command's prompt does.
Interactively, complete over what can be said."
  (interactive (list (completing-read "Voxmacs command: " (voxmacs--saying-table)
                                      nil nil nil 'voxmacs-run-command-history)))
  (if (called-interactively-p 'any)
      (voxmacs--say-later text)
    (voxmacs--execute-now text)))

(defvar voxmacs-run-command-history nil)

(defun voxmacs--saying-table ()
  "A completion table of what can be said for every action and command,
annotated with the first sentence of its documentation."
  (let ((commands (make-hash-table :test #'equal)))
    (pcase-dolist (`(,_ ,sayings ,command)
                   (append (voxmacs-help-entries 'voxmacs--actions) (voxmacs-help-entries 'voxmacs--commands)))
      (dolist (saying sayings)
        (puthash saying command commands)))
    (lambda (string predicate action)
      (if (eq action 'metadata)
          `(metadata (category . voxmacs-saying)
                     (annotation-function
                      . ,(lambda (saying)
                           (when-let* ((command (gethash saying commands)))
                             (concat "  " (voxmacs-help-summary command))))))
        (complete-with-action action commands string predicate)))))

(defconst voxmacs--mode-line-entry '(voxmacs-mode (:eval (voxmacs--mode-line)))
  "The voice state, in `mode-line-misc-info', which mode lines that hide
minor mode lighters still show.")

(defun voxmacs--mode-line ()
  (pcase (voxmacs-status)
    ('off " Vox:off")
    ('starting " Vox:...")
    ('asleep " Vox:asleep")
    ('awake (concat (propertize (pcase voxmacs-speech-mode
                                  ('dictation " Vox:DICTATE")
                                  ('mixed " Vox:MIXED")
                                  (_ " Vox:AWAKE"))
                                'face 'warning)
                    (voxmacs-heard-mode-line)))))

;;;###autoload
(define-minor-mode voxmacs-mode
  "Show hats everywhere and the voice state in the mode line."
  :global t
  (if voxmacs-mode
      (progn
        (add-to-list 'mode-line-misc-info voxmacs--mode-line-entry)
        (add-hook 'help-fns-describe-function-functions #'voxmacs-help-describe-function)
        (voxmacs-hats-enable)
        (voxmacs-load-macros)
        (add-hook 'voxmacs-state-change-functions #'voxmacs--on-state-change)
        (voxmacs-commands--events-mode 1)
        (when voxmacs-commands--table (voxmacs-commands-refresh))
        (add-hook 'after-load-functions #'voxmacs-commands--after-load)
        (add-hook 'kill-emacs-hook #'voxmacs--before-exit)
        (add-hook 'post-command-hook #'voxmacs--after-command)
        (add-hook 'post-command-hook #'voxmacs-help-suggest))
    (voxmacs-off)
    (setq mode-line-misc-info (delete voxmacs--mode-line-entry mode-line-misc-info))
    (remove-hook 'help-fns-describe-function-functions #'voxmacs-help-describe-function)
    (voxmacs-hats-disable)
    (remove-hook 'voxmacs-state-change-functions #'voxmacs--on-state-change)
    (voxmacs-commands--events-mode -1)
    (remove-hook 'after-load-functions #'voxmacs-commands--after-load)
    (remove-hook 'kill-emacs-hook #'voxmacs--before-exit)
    (remove-hook 'post-command-hook #'voxmacs--after-command)
    (remove-hook 'post-command-hook #'voxmacs-help-suggest)))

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
  "Take the hats off the screen, then let the helper close the microphone."
  (voxmacs-hats-clear-screen)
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
