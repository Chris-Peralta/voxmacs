;;; voxmacs-debug.el --- Debugger commands by voice -*- lexical-binding: t -*-

;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:

;; Talon's debugger commands, on gud (gdb, pdb...) and edebug: "debug
;; start", "step in", "step over", "step out", "continue", "debug
;; stop", and Cursorless's "break point <target>".  Each calls a command
;; here, which a `[remap ...]' binding points at another debugger (dape).

;;; Code:

(require 'voxmacs-edits)

(defvar gud-minor-mode)
(defvar gud-comint-buffer)
(defvar edebug-mode)
(declare-function gud-step "gud")
(declare-function gud-next "gud")
(declare-function gud-finish "gud")
(declare-function gud-cont "gud")
(declare-function gud-break "gud")
(declare-function edebug-step-in "edebug")
(declare-function edebug-next-mode "edebug")
(declare-function edebug-step-out "edebug")
(declare-function edebug-go-mode "edebug")
(declare-function edebug-set-breakpoint "edebug")
(declare-function edebug-defun "edebug")

(defun voxmacs-debugging-p ()
  "Whether a debugger runs in this buffer: gud or edebug."
  (or (bound-and-true-p gud-minor-mode) (bound-and-true-p edebug-mode)))

(defun voxmacs--debugger (gud edebug)
  "Call GUD under gud and EDEBUG under edebug, interactively with the
prefix argument, or refuse."
  (call-interactively
   (cond ((bound-and-true-p edebug-mode) edebug)
         ((bound-and-true-p gud-minor-mode) gud)
         (t (user-error "no debugger here")))))

(defun voxmacs-debug-start ()
  "Instrument the function at point for edebug in Emacs Lisp, or start gdb."
  (interactive)
  (if (derived-mode-p 'emacs-lisp-mode 'lisp-interaction-mode)
      (edebug-defun)
    (call-interactively #'gdb)))

(defun voxmacs-debug-stop ()
  "Stop the debugger: leave edebug, or kill gud's process."
  (interactive)
  (cond ((bound-and-true-p edebug-mode) (top-level))
        ((and (bound-and-true-p gud-comint-buffer) (get-buffer-process gud-comint-buffer))
         (kill-process (get-buffer-process gud-comint-buffer)))
        (t (user-error "no debugger here"))))

(defun voxmacs-debug-step-into ()
  "Step into the next call."
  (interactive)
  (voxmacs--debugger #'gud-step #'edebug-step-in))

(defun voxmacs-debug-step-over ()
  "Step over the next call."
  (interactive)
  (voxmacs--debugger #'gud-next #'edebug-next-mode))

(defun voxmacs-debug-step-out ()
  "Run until the current function returns."
  (interactive)
  (voxmacs--debugger #'gud-finish #'edebug-step-out))

(defun voxmacs-debug-continue ()
  "Run until the next breakpoint."
  (interactive)
  (voxmacs--debugger #'gud-cont #'edebug-go-mode))

(defun voxmacs-break-point ()
  "Set a breakpoint on the line at point."
  (interactive)
  (voxmacs--debugger #'gud-break #'edebug-set-breakpoint))

(voxmacs-define-commands
 'debugger '(("step in" voxmacs-debug-step-into :count t)
             ("step over" voxmacs-debug-step-over :count t)
             ("step out" voxmacs-debug-step-out)
             ("continue" voxmacs-debug-continue)
             ("debug stop" voxmacs-debug-stop))
 :when (lambda () (voxmacs-debugging-p)))

(provide 'voxmacs-debug)
;;; voxmacs-debug.el ends here
