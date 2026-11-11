;;; voxmacs-markup.el --- Markup scopes -*- lexical-binding: t -*-

;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:

;; Sections of Org, Markdown, outline and LaTeX headings, LaTeX
;; environments and commands, XML and HTML elements and their tags, and
;; notebook cells ("# %%" lines).  Found by scanning text, so they work
;; without a parser.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'outline)
(require 'voxmacs-languages)

(defconst voxmacs-markup--latex-levels
  '("part" "chapter" "section" "sub section" "sub sub section" "paragraph" "sub paragraph")
  "Scopes of the LaTeX sectioning commands, outermost first: each is its
command's name, spelled as the recognizer writes it.")

(defconst voxmacs-markup-scopes
  (append voxmacs-markup--latex-levels
          '("environment" "command" "element" "tags" "start tag" "end tag" "code cell"))
  "Scopes this file finds.")

(defconst voxmacs-markup--scan-limit 100000
  "Characters scanned around a target for tags and environments.")

(defun voxmacs-markup--trim-end (beg end)
  (save-excursion (goto-char end) (skip-chars-backward " \t\n" beg) (point)))

(defun voxmacs-markup--smallest (regions beg end)
  "The smallest of REGIONS containing BEG to END."
  (car (sort (seq-filter (lambda (r) (and (<= (car r) beg) (>= (cdr r) end))) regions)
             (lambda (a b) (< (- (cdr a) (car a)) (- (cdr b) (car b)))))))

(defun voxmacs-markup--outermost (regions region)
  "REGIONS inside REGION that no earlier one contains, in order."
  (let (out)
    (dolist (r (seq-sort-by #'car #'< regions) (nreverse out))
      (when (and (>= (car r) (car region)) (<= (cdr r) (cdr region))
                 (not (and out (<= (cdr r) (cdar out)))))
        (push r out)))))

;;;; Sections

(defun voxmacs-markup--command-name (scope)
  (string-replace " " "" scope))

(defun voxmacs-markup--latex-p ()
  (derived-mode-p 'tex-mode 'latex-mode 'LaTeX-mode))

(defun voxmacs-markup--headings ()
  "Headings as (START LEVEL KIND), lower levels outermost.  LaTeX's
\\end{document} ends every section, as a heading of level -1."
  (let ((case-fold-search nil) out)
    (save-excursion
      (goto-char (point-min))
      (cond
       ((voxmacs-markup--latex-p)
        (while (re-search-forward
                (concat "^[ \t]*\\(\\\\\\(" (regexp-opt (mapcar #'voxmacs-markup--command-name voxmacs-markup--latex-levels))
                        "\\)\\*?[[{]\\|\\\\end{document}\\)")
                nil t)
          (let ((kind (seq-find (lambda (l) (equal (voxmacs-markup--command-name l) (match-string 2)))
                                voxmacs-markup--latex-levels)))
            (push (list (match-beginning 1) (if kind (seq-position voxmacs-markup--latex-levels kind) -1) kind) out))))
       ((or (derived-mode-p 'org-mode) (voxmacs-languages--markdown-p))
        (let ((re (if (derived-mode-p 'org-mode) "^\\(\\*+\\) " "^\\(#\\{1,6\\}\\)[ \t]")))
          (while (re-search-forward re nil t)
            (unless (voxmacs-languages-block-at (match-beginning 0))
              (push (list (match-beginning 0) (length (match-string 1)) "section") out)))))
       ((or (derived-mode-p 'outline-mode) (bound-and-true-p outline-minor-mode))
        (while (re-search-forward (concat "^\\(?:" outline-regexp "\\)") nil t)
          (goto-char (match-beginning 0))
          (push (list (point) (funcall outline-level) "section") out)
          (forward-line 1)))))
    (nreverse out)))

(defun voxmacs-markup--sections (&optional kind)
  "Sections of KIND, or of every kind, as (START END LEVEL EXTENT): from
a heading to the next one at the same or an outer level, without the
blank lines before it, which EXTENT keeps."
  (cl-loop for (h . rest) on (voxmacs-markup--headings)
           when (and (nth 2 h) (or (null kind) (equal (nth 2 h) kind)))
           collect (let* ((next (seq-find (lambda (n) (<= (nth 1 n) (nth 1 h))) rest))
                          (extent (if next (car next) (point-max))))
                     (list (car h) (voxmacs-markup--trim-end (car h) extent) (nth 1 h) extent))))

(defun voxmacs-markup--section-iteration (kind pos)
  "Inside the heading of the section around the KIND sections near POS."
  (let* ((all (voxmacs-markup--sections))
         (own (if (voxmacs-markup--latex-p)
                  (seq-position voxmacs-markup--latex-levels kind)
                (or (nth 2 (voxmacs-markup--smallest-section all pos pos)) 1)))
         (parent (voxmacs-markup--smallest-section (seq-filter (lambda (s) (< (nth 2 s) own)) all) pos pos)))
    (if parent
        (save-excursion (goto-char (car parent)) (cons (min (nth 1 parent) (1+ (line-end-position))) (nth 1 parent)))
      (cons (point-min) (point-max)))))

(defun voxmacs-markup--smallest-section (sections beg end)
  "The smallest of SECTIONS whose extent holds BEG to END."
  (car (sort (seq-filter (lambda (s) (and (<= (car s) beg)
                                          (or (< end (nth 3 s)) (= end (nth 3 s) (point-max)))))
                         sections)
             (lambda (a b) (< (- (nth 1 a) (car a)) (- (nth 1 b) (car b)))))))

(defun voxmacs-markup--section-kind (scope)
  "The heading kind SCOPE names here: outside LaTeX, \"section\" is any."
  (if (voxmacs-markup--latex-p) scope (when (equal scope "section") "section")))

;;;; Paired tags

(defun voxmacs-markup--pairs (re beg end)
  "Matched pairs between BEG and END as (OPEN . CLOSE) regions.  RE
matches a tag, with group 1 non-empty for a closing one, group 2 its
name and group 3 non-empty when it closes itself.  A closing tag closes
the nearest open one of its name; open tags it skips stay unclosed, as
HTML's void elements do."
  (let (stack out (case-fold-search nil))
    (save-excursion
      (goto-char beg)
      (while (re-search-forward re end t)
        (let ((name (match-string-no-properties 2))
              (r (cons (match-beginning 0) (match-end 0))))
          (cond ((match-beginning 3) (push (cons r r) out))
                ((not (match-beginning 1)) (push (cons name r) stack))
                (t (when-let* ((open (assoc name stack)))
                     (setq stack (cdr (memq open stack)))
                     (push (cons (cdr open) r) out)))))))
    out))

(defconst voxmacs-markup--tag-re
  "<\\(/\\)?\\([[:alpha:]][-[:alnum:]_:.]*\\)\\(?:\"[^\"]*\"\\|'[^']*'\\|[^>\"'/]\\|/[^>]\\)*\\(/\\)?>")

(defconst voxmacs-markup--environment-re
  "\\\\\\(?:begin\\|\\(end\\)\\){\\([^}\n]+\\)}")

(defun voxmacs-markup--elements (scope beg end)
  "Pairs of tags or environments for SCOPE near BEG to END."
  (voxmacs-markup--pairs (if (equal scope "environment") voxmacs-markup--environment-re voxmacs-markup--tag-re)
                         (max (point-min) (- beg voxmacs-markup--scan-limit))
                         (min (point-max) (+ end voxmacs-markup--scan-limit))))

(defun voxmacs-markup--whole (pair)
  (cons (car (car pair)) (cdr (cdr pair))))

(defun voxmacs-markup--element-containing (scope beg end)
  "The pair whose whole region is the smallest around BEG to END."
  (let ((pairs (voxmacs-markup--elements scope beg end)))
    (when-let* ((r (voxmacs-markup--smallest (mapcar #'voxmacs-markup--whole pairs) beg end)))
      (seq-find (lambda (p) (equal (voxmacs-markup--whole p) r)) pairs))))

(defun voxmacs-markup--part (scope pair)
  (pcase scope
    ("start tag" (car pair))
    ("end tag" (cdr pair))
    (_ (voxmacs-markup--whole pair))))

(defun voxmacs-markup-tags (region)
  "The start and end tag of the element REGION is."
  (when-let* ((pair (voxmacs-markup--element-containing "element" (car region) (cdr region)))
              ((equal (voxmacs-markup--whole pair) region)))
    (if (equal (car pair) (cdr pair)) (list (car pair)) (list (car pair) (cdr pair)))))

;;;; LaTeX commands

(defun voxmacs-markup--group-end (from)
  "Position after the brace or bracket group starting at FROM."
  (let* ((open (char-after from))
         (close (if (eq open ?{) ?} ?\]))
         (depth 0) (pos from) found)
    (while (and (not found) (< pos (point-max)))
      (let ((c (char-after pos)))
        (cond ((eq c ?\\) (setq pos (1+ pos)))
              ((eq c open) (setq depth (1+ depth)))
              ((eq c close) (setq depth (1- depth)) (when (= depth 0) (setq found (1+ pos))))))
      (setq pos (1+ pos)))
    found))

(defun voxmacs-markup--command-at (start)
  "Region of the LaTeX command whose backslash is at START, with its
optional and brace arguments."
  (save-excursion
    (goto-char (1+ start))
    (if (looking-at "[[:alpha:]@]+\\*?") (goto-char (match-end 0)) (forward-char 1))
    (let (next)
      (while (and (memq (char-after) '(?{ ?\[)) (setq next (voxmacs-markup--group-end (point))))
        (goto-char next)))
    (cons start (point))))

(defun voxmacs-markup--command-containing (beg end)
  (save-excursion
    (goto-char (min (point-max) (1+ beg)))
    (let ((limit (max (point-min) (- beg voxmacs-markup--scan-limit))) found)
      (while (and (not found) (search-backward "\\" limit t))
        (let ((r (voxmacs-markup--command-at (point))))
          (when (and (<= (car r) beg) (>= (cdr r) end) (> (cdr r) (1+ (car r))))
            (setq found r))))
      found)))

(defun voxmacs-markup--commands (region)
  (let (out)
    (save-excursion
      (goto-char (car region))
      (while (search-forward "\\" (cdr region) t)
        (let ((r (voxmacs-markup--command-at (1- (point)))))
          (when (<= (cdr r) (cdr region)) (push r out))
          (goto-char (max (point) (cdr r))))))
    (nreverse out)))

;;;; Cells

(defun voxmacs-markup--cells ()
  "Notebook cells: from each \"# %%\" line, or the buffer's start, to the
next one."
  (let (starts)
    (save-excursion
      (goto-char (point-min))
      (while (re-search-forward "^[ \t]*\\s<+[ \t]*%%" nil t)
        (push (line-beginning-position) starts)
        (forward-line 1)))
    (when starts
      (let ((starts (nreverse starts)))
        (unless (string-blank-p (buffer-substring-no-properties (point-min) (car starts)))
          (push (point-min) starts))
        (cl-loop for (s . rest) on starts
                 collect (cons s (voxmacs-markup--trim-end s (or (car rest) (point-max)))))))))

;;;; Entry points

(defun voxmacs-markup-containing (scope beg end)
  "Region of the SCOPE around BEG to END, or nil."
  (pcase scope
    ((guard (member scope voxmacs-markup--latex-levels))
     (when-let* ((kind (voxmacs-markup--section-kind scope))
                 (section (voxmacs-markup--smallest-section (voxmacs-markup--sections kind) beg end)))
       (cons (car section) (nth 1 section))))
    ("command" (voxmacs-markup--command-containing beg end))
    ("code cell" (voxmacs-markup--smallest (voxmacs-markup--cells) beg end))
    (_ (when-let* ((pair (voxmacs-markup--element-containing scope beg end)))
         (voxmacs-markup--part scope pair)))))

(defun voxmacs-markup-instances (scope region)
  "Regions of the outermost SCOPEs in REGION, in order."
  (pcase scope
    ((guard (member scope voxmacs-markup--latex-levels))
     (when-let* ((kind (voxmacs-markup--section-kind scope)))
       (voxmacs-markup--outermost (mapcar (lambda (s) (cons (car s) (nth 1 s))) (voxmacs-markup--sections kind))
                                  region)))
    ("command" (voxmacs-markup--commands region))
    ("code cell" (voxmacs-markup--outermost (voxmacs-markup--cells) region))
    (_ (let* ((pairs (voxmacs-markup--elements scope (car region) (cdr region)))
              (wholes (voxmacs-markup--outermost (mapcar #'voxmacs-markup--whole pairs) region)))
         (mapcar (lambda (w) (voxmacs-markup--part scope (seq-find (lambda (p) (equal (voxmacs-markup--whole p) w)) pairs)))
                 wholes)))))

(defun voxmacs-markup-iteration (scope pos)
  "Region where \"every\" or an ordinal looks for SCOPE around POS."
  (pcase scope
    ((guard (member scope voxmacs-markup--latex-levels)) (voxmacs-markup--section-iteration scope pos))
    ((or "element" "tags" "start tag" "end tag" "environment")
     (let* ((kind (if (equal scope "environment") scope "element"))
            (own (voxmacs-markup--element-containing kind pos pos))
            (parent (and own (> (car (car own)) (point-min))
                         (voxmacs-markup--element-containing kind (1- (car (car own))) (cdr (cdr own))))))
       (if parent (cons (cdr (car parent)) (car (cdr parent))) (cons (point-min) (point-max)))))
    (_ (cons (point-min) (point-max)))))

(provide 'voxmacs-markup)
;;; voxmacs-markup.el ends here
