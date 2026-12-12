;;; voxmacs-mode.el --- Say phony's commands through Incant -*- lexical-binding: t -*-

;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:

;; `voxmacs-mode' listens through Incant and runs what is said: the
;; commands of a command set, such as Tome (`tome.el'), and a user's
;; `phony-defun' rules.  See README.md.

;;; Code:

(require 'voxmacs-grammar)
(require 'voxmacs-actions)
(require 'voxmacs-process)
(require 'voxmacs-install)
(require 'voxmacs-record)
(require 'voxmacs-heard)

(defvar voxmacs-run-command-history nil)

(defvar voxmacs-run-command-table #'ignore
  "Function giving the completion table `voxmacs-run-command' offers: what
the command set can say.")

(defun voxmacs-run-command (text)
  "Run command TEXT as if it had been spoken.  Called from Lisp, run it
now, as a phrase answering a running command's prompt does.
Interactively, complete over what can be said."
  (interactive (list (completing-read "Voxmacs command: " (funcall voxmacs-run-command-table)
                                      nil nil nil 'voxmacs-run-command-history)))
  (if (called-interactively-p 'any)
      (voxmacs--say-later text)
    (voxmacs--execute-now text)))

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

(defvar voxmacs-stdlib-module nil
  "The phony module whose rules provide phony-stdlib's interfaces, said
with the command set's words, while voxmacs is phony's engine, or nil.")

(defun voxmacs--provide-stdlib (on)
  "Provide phony-stdlib's interfaces from `voxmacs-stdlib-module' when ON,
unless another module provides them, or stop providing them.  Return
whether it changed."
  (let ((now (voxmacs-compat-provider-module 'phony-stdlib)))
    (cond
     ((and on (null now) voxmacs-stdlib-module)
      (voxmacs-compat-set-provider-module 'phony-stdlib voxmacs-stdlib-module) t)
     ((and (not on) now (eq now voxmacs-stdlib-module))
      (voxmacs-compat-set-provider-module 'phony-stdlib nil) t))))

(defun voxmacs-provide-stdlib ()
  "Provide phony-stdlib's interfaces from `voxmacs-stdlib-module' when
voxmacs is phony's engine and no module provides them yet: for a
command set loaded after `voxmacs-mode' turned on."
  (when (and voxmacs--phony-before (voxmacs--provide-stdlib t))
    (setf (nth 3 voxmacs--phony-before) t)))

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

(define-minor-mode voxmacs-mode
  "Listen for voice commands, and show the voice state in the mode line.
A command set turns its own parts on and off from `voxmacs-mode-hook'."
  :global t :group 'voxmacs
  (if voxmacs-mode
      (progn
        (add-to-list 'mode-line-misc-info voxmacs--mode-line-entry)
        (add-hook 'voxmacs-state-change-functions #'voxmacs--on-state-change)
        (voxmacs-loop--events-mode 1)
        (add-hook 'kill-emacs-hook #'voxmacs--before-exit)
        (add-hook 'read-passwd-mode-hook #'voxmacs--send-sensitive)
        (add-function :after after-focus-change-function #'voxmacs--send-focus)
        (add-hook 'post-command-hook #'voxmacs--after-command)
        (voxmacs--phony-take))
    (voxmacs-off)
    (voxmacs--phony-release)
    (setq mode-line-misc-info (delete voxmacs--mode-line-entry mode-line-misc-info))
    (remove-hook 'voxmacs-state-change-functions #'voxmacs--on-state-change)
    (voxmacs-loop--events-mode -1)
    (remove-hook 'kill-emacs-hook #'voxmacs--before-exit)
    (remove-hook 'read-passwd-mode-hook #'voxmacs--send-sensitive)
    (remove-function after-focus-change-function #'voxmacs--send-focus)
    (remove-hook 'post-command-hook #'voxmacs--after-command)))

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
  "Let the helper close the microphone."
  (voxmacs--stop))

(defun voxmacs-sleep ()
  "Stop acting on commands until the wake phrase, like saying \"sleep now\"."
  (interactive)
  (voxmacs-set-state 'asleep))

(defun voxmacs-wake ()
  "Act on commands again, like saying the wake phrase."
  (interactive)
  (voxmacs-set-state 'awake))

(provide 'voxmacs-mode)
;;; voxmacs-mode.el ends here
