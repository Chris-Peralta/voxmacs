;;; voxmacs.el --- Voice editing with hats -*- lexical-binding: t -*-

;; SPDX-License-Identifier: AGPL-3.0-or-later
;; Version: 0.0.3
;; Package-Requires: ((emacs "30.1") (hatty "2.2.0") (cursorfree "1.1.0") (multiple-cursors "1.4.0") (phony "4.2.0"))
;; URL: https://github.com/voxmacs/voxmacs

;;; Commentary:

;; Speak commands such as "chuck blue air" to edit tokens marked with
;; hatty hats.  See README.md.

;;; Code:

(require 'voxmacs-grammar)
(require 'voxmacs-vocabulary)
(require 'voxmacs-hats)
(require 'voxmacs-actions)
(require 'voxmacs-slots)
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

(defcustom voxmacs-phony-engine t
  "Whether `voxmacs-mode' makes voxmacs phony's recognition engine, so
the commands you define with `phony-defun' are said through voxmacs.
Turn it off to keep another engine, such as Talon."
  :type 'boolean
  :group 'voxmacs)

(defvar voxmacs--phony-before nil
  "phony's engine, evaluation function and mode before `voxmacs-mode',
and whether it made voxmacs provide phony-stdlib's interfaces.")

(defun voxmacs--provide-stdlib (on)
  "Provide phony-stdlib's interfaces from voxmacs when ON, unless another
module provides them, or stop providing them.  Return whether it changed."
  (let ((now (voxmacs-compat-provider-module 'phony-stdlib)))
    (cond
     ((and on (null now)) (voxmacs-compat-set-provider-module 'phony-stdlib 'voxmacs) t)
     ((and (not on) (eq now 'voxmacs)) (voxmacs-compat-set-provider-module 'phony-stdlib nil) t))))

(defun voxmacs--phony-take ()
  "Make voxmacs phony's engine, as `voxmacs-phony-engine' says."
  (when (and voxmacs-phony-engine (not voxmacs--phony-before))
    (setq voxmacs--phony-before (list phony-recognition-engine phony-ast-evaluation-function phony-mode
                                      (voxmacs--provide-stdlib t))
          voxmacs--phony-evaluation-function phony-ast-evaluation-function
          phony-recognition-engine 'voxmacs
          phony-ast-evaluation-function #'voxmacs--evaluate-phony)
    (voxmacs-compat-track-order t)
    (phony-mode 1)
    ;; phony exports when next idle; the helper may start before that.
    (voxmacs-grammar--refresh-user (voxmacs-compat-grammar))))

(defun voxmacs--phony-release ()
  "Give phony back the engine it had before `voxmacs--phony-take'."
  (when voxmacs--phony-before
    (pcase-let ((`(,engine ,evaluate ,mode ,provided) voxmacs--phony-before))
      (when provided (voxmacs--provide-stdlib nil))
      (voxmacs-compat-track-order nil)
      (setq phony-recognition-engine engine
            phony-ast-evaluation-function evaluate
            voxmacs--phony-before nil)
      (if mode (phony-request-export) (phony-mode -1)))
    (voxmacs-grammar-set-user-commands nil)))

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
        (voxmacs-loop--events-mode 1)
        (when voxmacs-commands--table (voxmacs-commands-refresh))
        (add-hook 'after-load-functions #'voxmacs-commands--after-load)
        (add-hook 'kill-emacs-hook #'voxmacs--before-exit)
        (add-hook 'read-passwd-mode-hook #'voxmacs--send-sensitive)
        (add-function :after after-focus-change-function #'voxmacs--send-focus)
        (add-hook 'post-command-hook #'voxmacs--after-command)
        (add-hook 'post-command-hook #'voxmacs-help-suggest)
        (voxmacs--phony-take))
    (voxmacs-off)
    (voxmacs--phony-release)
    (setq mode-line-misc-info (delete voxmacs--mode-line-entry mode-line-misc-info))
    (remove-hook 'help-fns-describe-function-functions #'voxmacs-help-describe-function)
    (voxmacs-hats-disable)
    (remove-hook 'voxmacs-state-change-functions #'voxmacs--on-state-change)
    (voxmacs-loop--events-mode -1)
    (remove-hook 'after-load-functions #'voxmacs-commands--after-load)
    (remove-hook 'kill-emacs-hook #'voxmacs--before-exit)
    (remove-hook 'read-passwd-mode-hook #'voxmacs--send-sensitive)
    (remove-function after-focus-change-function #'voxmacs--send-focus)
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
