;;; voxmacs-scopes.el --- Spoken scopes over a hat target -*- lexical-binding: t -*-

;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:

;; A scope widens the token under a hat: line and block come from
;; cursorfree; funk (function), arg (argument) and statement use
;; tree-sitter when the buffer has a parser, and defun, sexp and line
;; bounds otherwise.  `voxmacs-scopes-every' lists each instance of a
;; scope in a region.

;;; Code:

(require 'cl-lib)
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

(defun voxmacs-scopes--statement-node (pos)
  (treesit-parent-until (treesit-node-at pos) (voxmacs-scopes--node-predicate "statement") t))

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
  (when-let* ((node (voxmacs-scopes--statement-node pos)))
    (voxmacs-scopes--node-region node)))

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
  (with-current-buffer (cursorfree-buffer target)
    (voxmacs-scopes--apply scope target)))

(defun voxmacs-scopes--apply (scope target)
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
  "REGION, markers (START . END), widened to what deleting SCOPE removes.
An argument takes one neighboring comma with it: the one before, or
for a first argument the one after."
  (if (not (equal scope "arg"))
      region
    (with-current-buffer (marker-buffer (car region))
      (voxmacs-scopes--arg-removal region))))

(defun voxmacs-scopes--arg-removal (region)
  (save-excursion
    (goto-char (car region))
    (if (looking-back "[ \t]*,[ \t]*" (line-beginning-position))
        (cons (copy-marker (match-beginning 0)) (cdr region))
      (goto-char (cdr region))
      (if (looking-at "[ \t]*,[ \t]*")
          (cons (car region) (copy-marker (match-end 0)))
        region))))

;;;; Every

(defun voxmacs-scopes-every (scope target &optional within)
  "Targets for each SCOPE inside TARGET if WITHIN, else in the region
that holds SCOPE around TARGET: the argument list for arg, the
enclosing block for statement, the paragraph for line, and the buffer
for block and funk.  Signal `user-error' when there are none."
  (with-current-buffer (cursorfree-buffer target)
    (voxmacs-scopes--every scope target within)))

(defun voxmacs-scopes--every (scope target within)
  (let* ((region (cursorfree-region-content-region target))
         (region (if within
                     (cons (marker-position (car region)) (marker-position (cdr region)))
                   (voxmacs-scopes--iteration scope (car region)))))
    (or (save-excursion (voxmacs-scopes--instances scope region))
        (user-error "No %s there" scope))))

(defun voxmacs-scopes--iteration (scope pos)
  (pcase scope
    ("arg"
     (or (if (voxmacs-scopes--treesit-p)
             (when-let* ((node (treesit-parent-until
                                (treesit-node-at pos)
                                (lambda (n) (string-match-p voxmacs-scopes--argument-parents
                                                            (treesit-node-type n)))
                                t)))
               (voxmacs-scopes--node-region node))
           (when-let* ((open (nth 1 (syntax-ppss pos))))
             (cons (1+ open) (1- (scan-lists open 1 0)))))
         (user-error "No argument list there")))
    ((and "statement" (guard (voxmacs-scopes--treesit-p)))
     (if-let* ((statement (voxmacs-scopes--statement-node pos))
               (parent (treesit-node-parent statement)))
         (voxmacs-scopes--node-region parent)
       (cons (point-min) (point-max))))
    ((or "line" "statement")
     (let ((r (cursorfree-region-content-region (cursorfree-block (cursorfree-make-target (cons pos pos))))))
       (cons (marker-position (car r)) (marker-position (cdr r)))))
    (_ (cons (point-min) (point-max)))))

(defun voxmacs-scopes--instances (scope region)
  (pcase-let ((`(,beg . ,end) region))
    (cond
     ((and (member scope '("arg" "statement" "funk")) (voxmacs-scopes--treesit-p))
      (mapcar (lambda (r) (voxmacs-scopes--target r (voxmacs-scopes--separation scope)))
              (voxmacs-scopes--nodes region (voxmacs-scopes--node-predicate scope))))
     ((equal scope "funk")
      (let (out)
        (goto-char end)
        (while (and (beginning-of-defun) (>= (point) beg))
          (when-let* ((f (voxmacs-scopes--function (point))))
            (when (<= (cdr f) end)
              (push (voxmacs-scopes--target f 'paragraph) out))))
        out))
     (t (voxmacs-scopes--walk scope beg end)))))

(defun voxmacs-scopes--walk (scope beg end)
  "Instances of SCOPE from BEG to END, found by stepping over each one."
  (let (out)
    (goto-char beg)
    (while (progn (skip-chars-forward (if (equal scope "arg") ", \t\n" " \t\n") end)
                  (< (point) end))
      (let* ((target (voxmacs-scopes-apply scope (cursorfree-make-target (cons (point) (point)))))
             (r (cursorfree-region-content-region target)))
        (when (<= (cdr r) end) (push target out))
        (goto-char (max (cdr r) (1+ (point))))))
    (nreverse out)))

(defun voxmacs-scopes--separation (scope)
  (pcase scope ("arg" 'list) ("funk" 'paragraph) (_ 'line)))

(defun voxmacs-scopes--node-predicate (scope)
  (pcase scope
    ("arg" (lambda (n) (when-let* ((parent (treesit-node-parent n)))
                         (and (treesit-node-check n 'named)
                              (string-match-p voxmacs-scopes--argument-parents (treesit-node-type parent))))))
    ("statement" (lambda (n) (string-match-p voxmacs-scopes--statement-types (treesit-node-type n))))
    ("funk" (lambda (n) (string-match-p treesit-defun-type-regexp (treesit-node-type n))))))

(defun voxmacs-scopes--nodes (region pred)
  "Regions of the outermost nodes inside REGION that satisfy PRED."
  (let (out)
    (cl-labels ((walk (tree)
                  (pcase-dolist (`(,node . ,children) tree)
                    (let ((r (voxmacs-scopes--node-region node)))
                      (cond ((and (>= (car r) (car region)) (<= (cdr r) (cdr region))) (push r out))
                            ((and (< (car r) (cdr region)) (> (cdr r) (car region))) (walk children)))))))
      (walk (cdr (treesit-induce-sparse-tree (treesit-buffer-root-node) pred))))
    (nreverse out)))

(provide 'voxmacs-scopes)
;;; voxmacs-scopes.el ends here
