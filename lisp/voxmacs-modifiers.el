;;; voxmacs-modifiers.el --- Target modifier chains -*- lexical-binding: t -*-

;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:

;; A target's modifiers apply from the one nearest the mark outwards:
;; "inside round air" is the inside of the round around air.  Each step
;; maps every target to one or more targets.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'cursorfree-core)
(require 'voxmacs-scopes)
(require 'voxmacs-words)

(defun voxmacs-modifiers-apply (modifiers targets)
  "TARGETS changed by MODIFIERS, plists from `voxmacs-parse-command'.
\"head\" and \"tail\" followed by more modifiers extend each target
through the start or end of what those modifiers make of it, as in
Cursorless: \"head funk air\" runs from the function's start to air."
  (pcase-let ((`(,first . ,rest) modifiers))
    (cond
     ((null modifiers) targets)
     ((and rest (member (plist-get first :type) '("head" "tail")))
      (mapcar (lambda (target)
                (let* ((extent (voxmacs-scopes-region (car (voxmacs-modifiers-apply rest (list target)))))
                       (r (voxmacs-scopes-region target)))
                  (with-current-buffer (cursorfree-buffer target)
                    (voxmacs-scopes-target (if (equal (plist-get first :type) "head")
                                               (cons (min (car extent) (car r)) (cdr r))
                                             (cons (car r) (max (cdr extent) (cdr r))))
                                           :explicit t))))
              targets))
     ((member (plist-get first :type) '("content" "empty"))
      (let ((empty (equal (plist-get first :type) "empty")))
        (or (seq-filter (lambda (target) (eq empty (voxmacs-modifiers--blank-p target)))
                        (voxmacs-modifiers-apply rest targets))
            (user-error (if empty "Nothing empty there" "Nothing but blanks there")))))
     (t (mapcan (lambda (target) (voxmacs-modifiers--one first target))
                (voxmacs-modifiers-apply rest targets))))))

(defun voxmacs--range (kind start end)
  "Targets from START to END: one through both for \"past\", up to END
for \"until\", and between them for \"between\"; for \"slice\", one on
each line from START's to END's, in START's columns, with \"slice
until\" and \"slice between\" leaving out END's line or both ends'."
  (unless (eq (cursorfree-buffer start) (cursorfree-buffer end))
    (user-error "a range stays in one buffer"))
  (with-current-buffer (cursorfree-buffer start)
    (let ((a (voxmacs-scopes-region start)) (b (voxmacs-scopes-region end)))
      (when (> (car a) (car b)) (cl-rotatef a b))
      (pcase (split-string kind)
        (`("slice" . ,connective)
         (voxmacs--slice (voxmacs-scopes-region start) (voxmacs-scopes-region end) (car connective)))
        ('("past") (let ((target (cursorfree-past start end)))
                     (setf (cursorfree-region-properties target) (list :explicit t))
                     (list target)))
        ('("until") (list (voxmacs-scopes-target (cons (car a) (car b)) :explicit t)))
        ('("between") (list (voxmacs-scopes-target (cons (cdr a) (max (cdr a) (car b))) :explicit t)))))))

(defun voxmacs--slice (from to &optional connective)
  "Targets in FROM's columns on each line from FROM's to TO's, skipping
lines with nothing there, and TO's line for CONNECTIVE \"until\" and
both ends' for \"between\"."
  (save-excursion
    (let* ((cols (progn (goto-char (car from)) (cons (current-column) (progn (goto-char (cdr from)) (current-column)))))
           (first (line-number-at-pos (car from)))
           (last (line-number-at-pos (car to)))
           (step (if (<= first last) 1 -1))
           (lines (number-sequence (if (equal connective "between") (+ first step) first)
                                   (if (member connective '("until" "between")) (- last step) last)
                                   step))
           out)
      (dolist (line (sort lines #'<))
        (goto-char (point-min))
        (forward-line (1- line))
        (let* ((beg (progn (move-to-column (car cols)) (point)))
               (end (progn (move-to-column (cdr cols)) (point))))
          (when (< beg end) (push (voxmacs-scopes-target (cons beg end) :explicit t) out))))
      (nreverse out))))

(defun voxmacs-modifiers--one (modifier target)
  (let ((targets (voxmacs-modifiers--one-1 modifier target)))
    (if (equal (plist-get modifier :scope) "tags")
        (mapcan #'voxmacs-modifiers--both-tags targets)
      targets)))

(defun voxmacs-modifiers--both-tags (element)
  "The start and end tag of ELEMENT, each removed without joining."
  (with-current-buffer (cursorfree-buffer element)
    (mapcar (lambda (r) (voxmacs-scopes-target r :explicit t :just t))
            (voxmacs-markup-tags (voxmacs-scopes-region element)))))

(defun voxmacs-modifiers--one-1 (modifier target)
  (let ((scope (plist-get modifier :scope))
        (voxmacs-scopes-glyph (when-let* ((c (plist-get modifier :char))) (voxmacs-words-letter-char c))))
    (with-current-buffer (cursorfree-buffer target)
      (pcase (plist-get modifier :type)
        ("containing" (list (voxmacs-scopes-apply scope target)))
        ("every" (voxmacs-scopes-every scope target))
        ("grand" (list (voxmacs-scopes-grand scope target)))
        ("ordinal" (voxmacs-scopes-ordinal scope target (plist-get modifier :index)
                                           (plist-get modifier :count) (plist-get modifier :every)))
        ("relative" (voxmacs-scopes-relative scope target (plist-get modifier :offset)
                                             (plist-get modifier :count) (plist-get modifier :every)))
        ("range" (voxmacs--range (plist-get modifier :range)
                                 (car (voxmacs-scopes-ordinal scope target (plist-get modifier :index)))
                                 (car (voxmacs-scopes-ordinal scope target (plist-get modifier :to)))))
        ("count" (voxmacs-scopes-count scope target (plist-get modifier :count) (plist-get modifier :every)))
        ("head" (list (voxmacs-modifiers--explicit (cursorfree-line-left target))))
        ("tail" (list (voxmacs-modifiers--explicit (cursorfree-line-right target))))
        ("inside" (list (voxmacs-scopes-target (voxmacs-scopes-interior (voxmacs-modifiers--pair target modifier))
                                               :explicit t)))
        ("outside" (list (voxmacs-scopes-target (voxmacs-modifiers--pair target modifier) :explicit t)))
        ("bounds" (let* ((pair (voxmacs-modifiers--pair target))
                         (inside (voxmacs-scopes-interior pair)))
                    (list (voxmacs-scopes-target (cons (car pair) (car inside)) :explicit t :just t)
                          (voxmacs-scopes-target (cons (cdr inside) (cdr pair)) :explicit t :just t))))
        ("leading" (list (voxmacs-modifiers--delimiter target t)))
        ("trailing" (list (voxmacs-modifiers--delimiter target nil)))
        ("trim" (list (voxmacs-scopes-target (voxmacs-scopes--trim (voxmacs-scopes-region target)) :explicit t)))
        ("just" (list (voxmacs-scopes-target (voxmacs-scopes-region target) :explicit t :just t)))
        ("visible" (let ((window (or (get-buffer-window (current-buffer)) (selected-window))))
                     (list (voxmacs-scopes-target (cons (window-start window) (window-end window t))
                                                  :explicit t))))
        ((or "start of" "end of")
         (let* ((r (voxmacs-scopes-region target))
                (at (if (equal (plist-get modifier :type) "start of") (car r) (cdr r))))
           (list (voxmacs-scopes-target (cons at at) :explicit t :position t))))
        (type (error "Unknown modifier %S" type))))))

(defun voxmacs-modifiers--blank-p (target)
  (with-current-buffer (cursorfree-buffer target)
    (let ((r (voxmacs-scopes-region target)))
      (and (string-blank-p (buffer-substring-no-properties (car r) (cdr r))) t))))

(defun voxmacs-modifiers--explicit (target)
  (setf (cursorfree-region-properties target) (list :explicit t))
  target)

(defun voxmacs-modifiers--pair (target &optional modifier)
  "The delimited region TARGET is, or the smallest pair around it, of the
character MODIFIER names when it names one."
  (let ((r (voxmacs-scopes-region target))
        (scope (voxmacs-scopes-prop target :scope)))
    (cond
     ((plist-get modifier :char)
      (or (and voxmacs-scopes-glyph (voxmacs-scopes-char-pair voxmacs-scopes-glyph (car r) (cdr r)))
          (user-error "No %s pair around the target" (plist-get modifier :char))))
     ((voxmacs-scopes-delimited-p scope) r)
     ((voxmacs-scopes-containing "pair" (car r) (cdr r)))
     (t (user-error "No paired delimiters around the target")))))

(defun voxmacs-modifiers--delimiter (target leading)
  "The whitespace, and for a list element the comma, before TARGET when
LEADING, else after it."
  (let* ((r (voxmacs-scopes-region target))
         (listy (member (voxmacs-scopes-prop target :scope) '("arg" "item")))
         (region (save-excursion
                   (if leading
                       (progn (goto-char (car r))
                              (skip-chars-backward " \t")
                              (when (and listy (eq (char-before) ?,)) (backward-char))
                              (cons (point) (car r)))
                     (goto-char (cdr r))
                     (when (and listy (looking-at "[ \t]*,")) (goto-char (match-end 0)))
                     (skip-chars-forward " \t")
                     (cons (cdr r) (point))))))
    (when (= (car region) (cdr region))
      (user-error "Nothing %s the target" (if leading "before" "after")))
    (voxmacs-scopes-target region :explicit t :just t)))

(provide 'voxmacs-modifiers)
;;; voxmacs-modifiers.el ends here
