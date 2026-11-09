;;; voxmacs-commands.el --- Run Emacs commands by voice -*- lexical-binding: t -*-

;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:

;; "run save buffer" opens M-x with `save-buffer' filled in; "go ahead" presses
;; RET in the minibuffer and "cancel" presses C-g.  The spoken names come
;; from every interactive command Emacs knows, so newly loaded packages
;; add theirs.  Nothing runs without confirmation, since a misheard name
;; could be any command.

;;; Code:

(require 'voxmacs-grammar)

(defcustom voxmacs-command-spellings nil
  "Alist of (PART . SPOKEN) for parts of command names said differently.
For example (\"goto\" . \"go to\") makes `goto-line' \"go to line\"."
  :type '(alist :key-type string :value-type string)
  :group 'voxmacs
  :set (lambda (sym val)
         (set-default sym val)
         (when (fboundp 'voxmacs-commands-refresh) (voxmacs-commands-refresh))))

(defvar voxmacs-commands--table nil
  "Hash table from spoken name to command symbol, or nil until built.")

(defun voxmacs-commands--spoken (symbol)
  "What to say for SYMBOL, or nil when its name is not plain words.
Names with digits, punctuation or a \"--\" (internal) part are skipped."
  (let ((name (downcase (symbol-name symbol))))
    (when (string-match-p "\\`[a-z]+\\(-[a-z]+\\)*\\'" name)
      (voxmacs-grammar-normalize
       (mapconcat (lambda (part) (alist-get part voxmacs-command-spellings part nil #'equal))
                  (split-string name "-") " ")))))

(defun voxmacs-commands-refresh ()
  "Rebuild the spoken command names from the commands Emacs knows now."
  (let ((table (make-hash-table :test #'equal)))
    (mapatoms
     (lambda (sym)
       (when-let* (((commandp sym))
                   ((not (get sym 'byte-obsolete-info)))
                   (spoken (voxmacs-commands--spoken sym)))
         (let ((prev (gethash spoken table)))
           (when (or (not prev) (string< (symbol-name sym) (symbol-name prev)))
             (puthash spoken sym table))))))
    (setq voxmacs-commands--table table)
    (voxmacs-grammar-set-runtime-slot "emacs" (sort (hash-table-keys table) #'string<))))

(defun voxmacs-commands-ensure ()
  (unless voxmacs-commands--table (voxmacs-commands-refresh)))

(defun voxmacs-commands-lookup (spoken)
  (voxmacs-commands-ensure)
  (gethash spoken voxmacs-commands--table))

(defvar voxmacs-commands--refresh-timer nil)

(defun voxmacs-commands--after-load (_file)
  "Pick up commands from a newly loaded file once Emacs is idle."
  (when voxmacs-commands--table
    (unless (timerp voxmacs-commands--refresh-timer)
      (setq voxmacs-commands--refresh-timer
            (run-with-idle-timer 1 nil (lambda ()
                                         (setq voxmacs-commands--refresh-timer nil)
                                         (voxmacs-commands-refresh)))))))

(add-hook 'after-load-functions #'voxmacs-commands--after-load)

;;;; Prompting

(defun voxmacs-commands-prompt (command)
  "Open M-x with COMMAND filled in, from the command loop.
Voice commands arrive in a process filter, where a minibuffer would
block further input and C-g would not quit, so this queues an event."
  (setq unread-command-events
        (append unread-command-events (list (list 'voxmacs-run command)))))

(defun voxmacs-commands--read (event)
  "Run M-x with the command carried by EVENT filled in."
  (interactive "e")
  (let ((name (symbol-name (cadr event))))
    (minibuffer-with-setup-hook (lambda () (insert name))
      (call-interactively #'execute-extended-command))))

(define-key global-map [voxmacs-run] #'voxmacs-commands--read)

(defun voxmacs-commands-press (key)
  "Press KEY in the active minibuffer.  Return nil when there is none."
  (when (active-minibuffer-window)
    (setq unread-command-events (append unread-command-events (list key)))
    t))

(provide 'voxmacs-commands)
;;; voxmacs-commands.el ends here
