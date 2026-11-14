;;; voxmacs-git.el --- Git hunks and conflicts at a target -*- lexical-binding: t -*-

;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:

;; "git stage", "git no stage" and "git restore" act on the hunks a
;; target's lines overlap, with git itself; "git accept" keeps the side
;; of a conflict the target is in.  Each is a command on the region, so
;; a `[remap voxmacs-git-stage]' binding (diff-hl, magit) replaces it.

;;; Code:

(require 'cl-lib)
(require 'voxmacs-edits)

(defvar vc-git-program)
(declare-function smerge-keep-current "smerge-mode")

(defun voxmacs-git--lines ()
  "The active region, or point to point, as a list."
  (if (use-region-p) (list (region-beginning) (region-end)) (list (point) (point))))

(defun voxmacs-git--check ()
  "Refuse unless this buffer visits a saved file under git."
  (unless (and buffer-file-name (eq (vc-backend buffer-file-name) 'Git))
    (user-error "not a file under git"))
  (when (buffer-modified-p)
    (user-error "save the buffer first")))

(defun voxmacs-git--run (input &rest args)
  "Run git with ARGS in this file's directory, INPUT on stdin when
non-nil.  Return its output, refusing with it when git fails."
  (require 'vc-git)
  (let ((dir default-directory))
    (with-temp-buffer
      (let* ((default-directory dir)
             (status (if input
                         (progn (insert input)
                                (apply #'call-process-region (point-min) (point-max) vc-git-program t t nil args))
                       (apply #'process-file vc-git-program nil t nil args))))
        (unless (eql status 0)
          (user-error "git: %s" (string-trim (buffer-string))))
        (buffer-string)))))

(defun voxmacs-git--hunks (cached)
  "This file's diff as (HEADER . HUNKS), without context: the index
against the file, or with CACHED the last commit against the index.
Each hunk is (START COUNT TEXT OLD-COUNT), START and COUNT its lines
in the newer version."
  (let* ((file (file-relative-name buffer-file-name))
         (diff (apply #'voxmacs-git--run nil "--no-pager" "diff" "--no-color" "--no-ext-diff" "-U0"
                      (append (and cached '("--cached")) (list "--" file))))
         (at (string-match "^@@" diff)))
    (when at
      (cons (substring diff 0 at)
            (mapcar (lambda (hunk)
                      (string-match "\\`@@ -[0-9]+\\(?:,\\([0-9]+\\)\\)? \\+\\([0-9]+\\)\\(?:,\\([0-9]+\\)\\)? @@" hunk)
                      (let ((count (lambda (n) (if (match-string n hunk) (string-to-number (match-string n hunk)) 1))))
                        (list (string-to-number (match-string 2 hunk)) (funcall count 3) hunk (funcall count 1))))
                    (voxmacs-git--split (substring diff at)))))))

(defun voxmacs-git--split (hunks)
  "HUNKS, the text of a diff's hunks, as one string per hunk."
  (let ((starts nil) (at 0))
    (while (string-match "^@@" hunks at)
      (push (match-beginning 0) starts)
      (setq at (1+ (match-beginning 0))))
    (setq starts (nreverse starts))
    (cl-mapcar (lambda (beg end) (substring hunks beg end)) starts (append (cdr starts) (list nil)))))

(defun voxmacs-git--line-range (beg end)
  "The first and last lines from BEG to END, END at a line start not counting."
  (list (line-number-at-pos beg)
        (line-number-at-pos (if (and (> end beg) (= end (save-excursion (goto-char end) (line-beginning-position))))
                                (1- end)
                              end))))

(defun voxmacs-git--index-line (line hunks)
  "LINE of the file as the index numbers it, HUNKS being the unstaged ones."
  (let ((shift 0))
    (pcase-dolist (`(,start ,count ,_ ,old) hunks)
      (when (< (+ start (max count 1) -1) line)
        (cl-incf shift (- count old))))
    (- line shift)))

(defun voxmacs-git--overlapping (hunks first last)
  "The HUNKS touching the lines FIRST to LAST."
  (seq-filter (pcase-lambda (`(,start ,count . ,_))
                ;; A deletion sits between lines START and START + 1.
                (if (zerop count)
                    (<= first (1+ start) (1+ last))
                  (and (<= start last) (<= first (+ start count -1)))))
              hunks))

(defun voxmacs-git--apply (cached beg end &rest args)
  "Apply to the index, with git apply ARGS, the hunks of the CACHED or
uncached diff touching the lines from BEG to END."
  (voxmacs-git--check)
  (pcase-let* ((lines (voxmacs-git--line-range beg end))
               (lines (if cached
                          (let ((unstaged (cdr (voxmacs-git--hunks nil))))
                            (mapcar (lambda (l) (voxmacs-git--index-line l unstaged)) lines))
                        lines))
               (`(,header . ,hunks) (or (voxmacs-git--hunks cached) (user-error "no changes here")))
               (chosen (or (apply #'voxmacs-git--overlapping hunks lines) (user-error "no changes here"))))
    (apply #'voxmacs-git--run (concat header (mapconcat #'caddr chosen ""))
           "apply" "--cached" "--unidiff-zero" (append args '("-")))
    (vc-refresh-state)
    (message "%s %d hunk%s" (if cached "Unstaged" "Staged") (length chosen) (if (cdr chosen) "s" ""))))

(defun voxmacs-git-stage (beg end)
  "Stage the changes on the lines from BEG to END, the region's or point's."
  (interactive (voxmacs-git--lines))
  (voxmacs-git--apply nil beg end))

(defun voxmacs-git-unstage (beg end)
  "Unstage the staged changes on the lines from BEG to END."
  (interactive (voxmacs-git--lines))
  (voxmacs-git--apply t beg end "-R"))

(defun voxmacs-git-revert (beg end)
  "Put back the staged text of the changed lines from BEG to END."
  (interactive (voxmacs-git--lines))
  (voxmacs-git--check)
  (let ((chosen (or (apply #'voxmacs-git--overlapping (cdr (voxmacs-git--hunks nil)) (voxmacs-git--line-range beg end))
                    (user-error "no changes here"))))
    (save-excursion
      (pcase-dolist (`(,start ,count ,text . ,_) (sort chosen (lambda (a b) (> (car a) (car b)))))
        (let ((old (voxmacs-git--old-text text)))
          (goto-char (point-min))
          (forward-line (if (zerop count) start (1- start)))
          (delete-region (point) (progn (forward-line count) (point)))
          (insert old))))))

(defun voxmacs-git--old-text (hunk)
  "The lines HUNK removes, with the final newline only if they had one."
  (let ((old "") (removing nil))
    (dolist (line (split-string hunk "\n"))
      (cond ((string-prefix-p "-" line) (setq old (concat old (substring line 1) "\n") removing t))
            ((string-prefix-p "\\" line) (when removing (setq old (string-remove-suffix "\n" old))))
            (t (setq removing nil))))
    old))

(defun voxmacs-git-accept (beg _end)
  "Keep the side of the conflict at BEG."
  (interactive (voxmacs-git--lines))
  (require 'smerge-mode)
  (goto-char beg)
  (smerge-keep-current))

(voxmacs-define-actions
 'git '(("git stage" voxmacs-git-stage
         :cursorless ("git stage, git no stage, git restore" "the editor's source control"
                      "git itself, on the hunks the target's lines touch, in a saved file; remap the commands for diff-hl or magit"))
        ("git no stage" voxmacs-git-unstage)
        ("git restore" voxmacs-git-revert :edits t))
 :when 'vc-mode)

(voxmacs-define-actions
 'git-conflicts '(("git accept" voxmacs-git-accept :edits t
                   :cursorless (nil "accepts the conflict's change" "keeps the side of the conflict the target is in, with smerge")))
 :when 'smerge-mode)

(provide 'voxmacs-git)
;;; voxmacs-git.el ends here
