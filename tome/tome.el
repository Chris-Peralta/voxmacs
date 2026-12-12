;;; tome.el --- Voice editing with hats -*- lexical-binding: t -*-

;; SPDX-License-Identifier: AGPL-3.0-or-later
;; Version: 0.0.3
;; Package-Requires: ((emacs "30.1") (voxmacs "0.0.3") (hatty "2.2.0") (cursorfree "1.1.0") (multiple-cursors "1.4.0") (phony "4.2.0"))
;; URL: https://github.com/voxmacs/voxmacs

;;; Commentary:

;; Tome is voxmacs's command set: speak commands such as "chuck blue
;; air" to edit tokens marked with hatty hats.  It turns its own parts
;; on and off with `voxmacs-mode'.  See README.md.

;;; Code:

;; Installing Tome makes it what voxmacs hears.
;;;###autoload (with-eval-after-load 'voxmacs-mode (require 'tome))
;;;###autoload (autoload 'voxmacs-tutorial "tome" nil t)
;;;###autoload (autoload 'voxmacs-tutorial-code "tome" nil t)

(require 'voxmacs-mode)
(require 'voxmacs-vocabulary)
(require 'voxmacs-hats)
(require 'voxmacs-act)
(require 'voxmacs-slots)
(require 'voxmacs-edits)
(require 'voxmacs-controls)
(require 'voxmacs-git)
(require 'voxmacs-debug)
(require 'voxmacs-snippets)
(require 'voxmacs-commands)
(require 'voxmacs-help)
(require 'voxmacs-tutorial)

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

(setq voxmacs-run-command-table #'voxmacs--saying-table)

(defun voxmacs--tome-mode ()
  "Turn Tome's parts on or off as `voxmacs-mode' is: hats everywhere,
help, keyboard macros said by name and Emacs's commands said by name."
  (if voxmacs-mode
      (progn
        (add-hook 'help-fns-describe-function-functions #'voxmacs-help-describe-function)
        (voxmacs-hats-enable)
        (voxmacs-load-macros)
        (when voxmacs-commands--table (voxmacs-commands-refresh))
        (add-hook 'after-load-functions #'voxmacs-commands--after-load)
        ;; Before the helper stops.
        (add-hook 'kill-emacs-hook #'voxmacs-hats-clear-screen -50)
        (add-hook 'post-command-hook #'voxmacs-help-suggest))
    (remove-hook 'help-fns-describe-function-functions #'voxmacs-help-describe-function)
    (voxmacs-hats-disable)
    (remove-hook 'after-load-functions #'voxmacs-commands--after-load)
    (remove-hook 'kill-emacs-hook #'voxmacs-hats-clear-screen)
    (remove-hook 'post-command-hook #'voxmacs-help-suggest)))

(add-hook 'voxmacs-mode-hook #'voxmacs--tome-mode)

;; Loaded after the mode turned on.
(when voxmacs-mode
  (voxmacs--tome-mode)
  (voxmacs-provide-stdlib))
(when voxmacs-loop--events-mode (voxmacs-compat-run-once (voxmacs-loop-commands) t))

(provide 'tome)
;;; tome.el ends here
