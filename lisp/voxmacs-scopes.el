;;; voxmacs-scopes.el --- Spoken scopes over a hat target -*- lexical-binding: t -*-

;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:

;; A scope widens the token under a hat: line and block come from
;; cursorfree; funk (function), arg (argument) and statement use
;; tree-sitter when the buffer has a parser, and defun, sexp and line
;; bounds otherwise.

;;; Code:

(require 'treesit)
(require 'cursorfree-core)

(defconst voxmacs-scopes--argument-parents
  "\\`\\(argument_list\\|arguments\\|formal_parameters\\|parameters\\|parameter_list\\|call_arguments\\)\\'"
  "Tree-sitter node types whose children are arguments or parameters.")

(defconst voxmacs-scopes--statement-types
  "\\(statement\\|declaration\\)\\'"
  "Tree-sitter node types that are statements.")

(defun voxmacs-scopes--node-region (node)
  (cons (treesit-node-start node) (treesit-node-end node)))

(defun voxmacs-scopes--treesit-p ()
  (and (fboundp 'treesit-parser-list) (treesit-parser-list)))

(defun voxmacs-scopes--function (pos)
  (save-excursion
    (goto-char pos)
    (if-let* (((voxmacs-scopes--treesit-p))
              (node (treesit-defun-at-point)))
        (voxmacs-scopes--node-region node)
      (when-let* ((bounds (bounds-of-thing-at-point 'defun)))
        (goto-char (cdr bounds))
        (skip-chars-backward " \t\n" (car bounds))
        (cons (car bounds) (point))))))

(defun voxmacs-scopes--enclosing (pos pred)
  "Region of the innermost node at POS, or an ancestor, satisfying PRED."
  (when-let* ((node (treesit-parent-until (treesit-node-at pos) pred t)))
    (voxmacs-scopes--node-region node)))

(defun voxmacs-scopes--argument (pos)
  (if (voxmacs-scopes--treesit-p)
      (voxmacs-scopes--enclosing
       pos (lambda (n)
             (when-let* ((parent (treesit-node-parent n)))
               (string-match-p voxmacs-scopes--argument-parents
                               (treesit-node-type parent)))))
    (save-excursion
      (goto-char pos)
      (bounds-of-thing-at-point 'sexp))))

(defun voxmacs-scopes--statement (pos)
  (voxmacs-scopes--enclosing
   pos (lambda (n) (string-match-p voxmacs-scopes--statement-types (treesit-node-type n)))))

(defun voxmacs-scopes--target (region separation)
  "Target on REGION whose neighbors, brought before or after it, are
separated by SEPARATION: `line', `paragraph' or `list'."
  (let ((between (pcase separation
                   ('line (save-excursion
                            (goto-char (car region))
                            (concat "\n" (make-string (current-indentation) ?\s))))
                   ('paragraph "\n\n")
                   ('list ", "))))
    (cursorfree-make-target region :pre-insertion-string between :post-insertion-string between)))

(defun voxmacs-scopes-apply (scope target)
  "Widen cursorfree TARGET to SCOPE, a scope word or nil.
Signal `user-error' when the scope does not apply here."
  (pcase scope
    ('nil target)
    ("line" (cursorfree-line target))
    ("block" (cursorfree-block target))
    ("statement"
     (if (voxmacs-scopes--treesit-p)
         (voxmacs-scopes--target
          (or (voxmacs-scopes--statement (car (cursorfree-region-content-region target)))
              (user-error "No statement around the target"))
          'line)
       (cursorfree-line target)))
    ((or "funk" "arg")
     (let* ((pos (car (cursorfree-region-content-region target)))
            (region (if (equal scope "funk")
                        (voxmacs-scopes--function pos)
                      (voxmacs-scopes--argument pos))))
       (unless region
         (user-error "No %s around the target" (if (equal scope "funk") "function" "argument")))
       (voxmacs-scopes--target region (if (equal scope "funk") 'paragraph 'list))))
    (_ (error "Unknown scope %S" scope))))

(defun voxmacs-scopes-removal (scope region)
  "REGION, a (START . END) cons, widened to what deleting SCOPE removes.
An argument takes one neighboring comma with it: the one before, or
for a first argument the one after."
  (if (not (equal scope "arg"))
      region
    (save-excursion
      (goto-char (car region))
      (if (looking-back "[ \t]*,[ \t]*" (line-beginning-position))
          (cons (match-beginning 0) (cdr region))
        (goto-char (cdr region))
        (if (looking-at "[ \t]*,[ \t]*")
            (cons (car region) (match-end 0))
          region)))))

(provide 'voxmacs-scopes)
;;; voxmacs-scopes.el ends here
