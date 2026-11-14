;;; voxmacs-help.el --- What to say, from the definitions -*- lexical-binding: t -*-

;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:

;; `voxmacs-help' lists every action and command, custom ones included,
;; with how to say it after `voxmacs-spoken-forms' and the first
;; sentence of its documentation.

;;; Code:

(require 'help-mode)
(require 'voxmacs-actions)

(defun voxmacs-help-summary (command)
  "The first sentence of COMMAND's documentation, on one line."
  (let ((doc (string-replace "\n" " " (car (split-string (or (documentation command t) "") "\n\n")))))
    (if (string-match "\\`.*?\\.\\( \\|\\'\\)" doc) (string-trim (match-string 0 doc)) doc)))

(defun voxmacs-help-entries (registry)
  "REGISTRY's entries in definition order, as (NAME SAYINGS COMMAND)."
  (mapcar (pcase-lambda (`(,name . ,props))
            (list name (or (voxmacs-grammar-sayings name) (list name)) (plist-get props :command)))
          (reverse (symbol-value registry))))

(defun voxmacs-help--section (title registry)
  (insert (propertize title 'face 'help-for-help-header) "\n\n")
  (pcase-dolist (`(,_ ,sayings ,command) (voxmacs-help-entries registry))
    (dolist (saying sayings)
      (insert "  " saying "\n"))
    (insert "      ")
    (insert-text-button (symbol-name command) 'type 'help-function 'help-args (list command))
    (insert "  " (voxmacs-help-summary command) "\n")))

;;;###autoload
(defun voxmacs-help ()
  "List what to say for every action and command."
  (interactive)
  (help-setup-xref (list #'voxmacs-help) (called-interactively-p 'interactive))
  (with-help-window "*voxmacs help*"
    (with-current-buffer standard-output
      (insert "Words in <angle brackets> name a list or a rule, such as <target>\n"
              "for a hat or \"this\" and <small> for a number; [brackets] are optional.\n\n")
      (voxmacs-help--section "Actions" 'voxmacs--actions)
      (insert "\n")
      (voxmacs-help--section "Commands" 'voxmacs--commands))))

(provide 'voxmacs-help)
;;; voxmacs-help.el ends here
