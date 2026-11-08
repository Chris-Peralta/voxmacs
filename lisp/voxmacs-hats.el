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
A list of (COLOR CHAR POS), where COLOR is a color name or \"default\",
CHAR a character and POS a buffer position or (LINE . COLUMN), at the
start of the session.  Pinned hats are markers, so they move with edits
like real ones and are never reallocated.")

(defvar-local voxmacs-hats--pinned nil
  "Markers for `voxmacs-hats-test-map', as (COLOR CHAR MARKER).")

(defun voxmacs-hats--position (pos)
  (if (consp pos)
      (save-excursion
        (goto-char (point-min))
        (forward-line (1- (car pos)))
        (+ (point) (cdr pos)))
    pos))

(defun voxmacs-hats--pinned ()
  (or voxmacs-hats--pinned
      (setq voxmacs-hats--pinned
            (mapcar (pcase-lambda (`(,color ,char ,pos))
                      (list color char (copy-marker (voxmacs-hats--position pos))))
                    voxmacs-hats-test-map))))

(defun voxmacs-hats--token-at (pos)
  "Bounds of the word or symbol at POS, or the single character there."
  (save-excursion
    (goto-char pos)
    (if (memq (char-syntax (char-after pos)) '(?w ?_))
        (cons (progn (skip-syntax-backward "w_") (point))
              (progn (goto-char pos) (skip-syntax-forward "w_") (point)))
      (cons pos (1+ pos)))))

(defun voxmacs-hats-resolve (color char)
  "Bounds (BEG . END) of the token under the COLOR hat on CHAR in this buffer.
Return nil when there is no such hat here."
  (if voxmacs-hats-test-map
      (when-let* ((hat (seq-find (pcase-lambda (`(,c ,ch ,m))
                                   (and (equal c color) (eq ch char)))
                                 (voxmacs-hats--pinned)))
                  ((< (nth 2 hat) (point-max))))
        (voxmacs-hats--token-at (nth 2 hat)))
    (when-let* ((region (hatty-locate-token char (intern color)))
                ((eq (marker-buffer (car region)) (current-buffer))))
      (cons (marker-position (car region)) (marker-position (cdr region))))))

(provide 'voxmacs-hats)
;;; voxmacs-hats.el ends here
