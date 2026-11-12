;;; voxmacs-hats.el --- Hats via hatty.el -*- lexical-binding: t -*-

;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:

;; Hats are allocated and drawn by hatty.el.  This file maps spoken
;; colors and letters onto hatty and adds a pinned hat map for tests,
;; where window geometry is not reliable.

;;; Code:

(require 'hatty)
(require 'voxmacs-grammar)

(defgroup voxmacs nil "Voice editing." :group 'editing)

(defvar voxmacs-hats-test-map nil
  "When non-nil, pins hats and bypasses hatty.
A list of (COLOR CHAR POS [BUFFER]), where COLOR is a color name or
\"default\", CHAR a character, POS a buffer position or (LINE . COLUMN)
at the start of the session, and BUFFER a buffer name, by default the
current buffer when the first hat resolves.  Pinned hats are markers,
so they move with edits like real ones and are never reallocated.")

(defvar voxmacs-hats--pinned nil
  "(MAP . HATS): `voxmacs-hats-test-map' and its hats as (COLOR CHAR MARKER).")

(defun voxmacs-hats--position (pos)
  (if (consp pos)
      (save-excursion
        (goto-char (point-min))
        (forward-line (1- (car pos)))
        (+ (point) (cdr pos)))
    pos))

(defun voxmacs-hats--pinned ()
  (unless (and (eq (car voxmacs-hats--pinned) voxmacs-hats-test-map)
               (seq-every-p (lambda (hat) (marker-buffer (nth 2 hat))) (cdr voxmacs-hats--pinned)))
    (setq voxmacs-hats--pinned
          (cons voxmacs-hats-test-map
                (mapcar (pcase-lambda (`(,color ,char ,pos ,buffer))
                          (with-current-buffer (or buffer (current-buffer))
                            (list color char (copy-marker (voxmacs-hats--position pos)))))
                        voxmacs-hats-test-map))))
  (cdr voxmacs-hats--pinned))

(defun voxmacs-hats--token-at (marker)
  "Markers around the word or symbol at MARKER, or the single character there."
  (with-current-buffer (marker-buffer marker)
    (save-excursion
      (goto-char marker)
      (if (memq (char-syntax (char-after)) '(?w ?_))
          (cons (progn (skip-syntax-backward "w_") (point-marker))
                (progn (goto-char marker) (skip-syntax-forward "w_") (point-marker)))
        (cons (point-marker) (copy-marker (1+ marker)))))))

(defun voxmacs-hats--matches-p (ch char)
  "Whether a hat on CH answers to CHAR, nil meaning any character without
a spoken word (\"special\")."
  (if char (eq ch char) (not (memq ch (voxmacs-grammar-graphemes)))))

(defun voxmacs-hats-resolve (color char)
  "Markers (BEG . END) around the token under the COLOR hat on CHAR, or
with CHAR nil on a character without a spoken word.  The hat may be in
any visible window.  Return nil when there is none."
  (if voxmacs-hats-test-map
      (when-let* ((hat (seq-find (pcase-lambda (`(,c ,ch ,m))
                                   (and (equal c color) (voxmacs-hats--matches-p ch char)
                                        (get-buffer-window (marker-buffer m) t)
                                        (< m (with-current-buffer (marker-buffer m) (point-max)))))
                                 (voxmacs-hats--pinned))))
        (voxmacs-hats--token-at (nth 2 hat)))
    (when-let* ((region (if char (hatty-locate-token char (intern color))
                          (voxmacs-hats--special (intern color)))))
      (cons (copy-marker (car region)) (copy-marker (cdr region))))))

(defun voxmacs-hats--special (color)
  "Token region of the COLOR hat on a character without a spoken word."
  (when-let* ((hat (seq-find (lambda (hat) (and (eq (hatty--hat-color hat) color)
                                                (eq (hatty--hat-shape hat) 'default)
                                                (voxmacs-hats--matches-p (hatty--hat-character hat) nil)))
                             (mapcan (lambda (buffer) (copy-sequence (buffer-local-value 'hatty--hats buffer)))
                                     (delete-dups (mapcar #'window-buffer (window-list-1 nil nil 'visible)))))))
    (hatty--hat-token-region hat)))

(provide 'voxmacs-hats)
;;; voxmacs-hats.el ends here
