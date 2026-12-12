;;; voxmacs-hats.el --- Hats via hatty.el -*- lexical-binding: t -*-

;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:

;; Hats are allocated and drawn by hatty.el.  This file maps spoken
;; colors, shapes and letters onto hatty and adds a pinned hat map for
;; tests, where window geometry is not reliable.

;;; Code:

(require 'cl-lib)
(require 'hatty)
(require 'voxmacs-compat-edit)
(require 'voxmacs-grammar)
(require 'voxmacs-words)
(require 'voxmacs-record)

(defgroup voxmacs-hats nil "The hats Tome draws." :group 'voxmacs)

(defface voxmacs-hat-navy '((t :foreground "#3a3fa8")) "Navy hat color.")
(defface voxmacs-hat-apricot '((t :foreground "#f2a66b")) "Apricot hat color.")
(defface voxmacs-hat-user-color-three '((t :foreground "#6b8e23")) "Hat color \"user color three\".")
(defface voxmacs-hat-user-color-four
  '((((background dark)) :foreground "#e0e0e0") (t :foreground "#8a6d3b"))
  "Hat color \"user color four\".")

(defun voxmacs-hats--set-style (symbol value)
  (set-default symbol value)
  (when (and (bound-and-true-p voxmacs-mode) (fboundp 'voxmacs-hats-apply-styles))
    (voxmacs-hats-apply-styles)))

(defcustom voxmacs-hats t
  "Whether hats are drawn.  When nil, hatty does no work, the lines keep
their spacing, and commands name targets by scopes, positions and marks
only: \"take air\" is not a command."
  :type 'boolean
  :set #'voxmacs-hats--set-style)

(defcustom voxmacs-hat-shapes nil
  "Hat shapes drawn besides the plain one, as in Cursorless's hat shape
settings, which are off by default.  More shapes put hats on more tokens
but make commands longer: \"chuck blue fox air\"."
  :type '(set (const ex) (const fox) (const wing) (const hole) (const frame)
              (const curve) (const eye) (const play) (const cross) (const bolt))
  :set #'voxmacs-hats--set-style)

(defcustom voxmacs-hat-colors '(blue green red pink yellow)
  "Which of the five default hat colors are drawn, as Cursorless's hat
color settings.  Fewer colors make hats easier to tell apart but put
them on fewer tokens.  Uncolored hats are always drawn."
  :type '(set (const blue) (const green) (const red) (const pink) (const yellow))
  :set #'voxmacs-hats--set-style)

(defcustom voxmacs-hat-extra-colors nil
  "Hat colors drawn besides the default five, as Cursorless's user colors."
  :type '(set (const navy) (const apricot) (const user-color-three) (const user-color-four))
  :set #'voxmacs-hats--set-style)

(defconst voxmacs-hats--spoken-shapes '(("glim" . eye))
  "Spoken shape words that are not hatty's name for the shape.")

(defun voxmacs-hats--color (word)
  "hatty's color symbol for spoken color WORD."
  (intern (string-replace " " "-" word)))

(defun voxmacs-hats--shape (word)
  "hatty's shape symbol for spoken shape WORD."
  (or (cdr (assoc word voxmacs-hats--spoken-shapes)) (intern word)))

(defvar voxmacs-hats--saved nil
  "hatty's shapes and colors, as (SHAPES . COLORS), before voxmacs changed them.")

(defun voxmacs-hats-apply-styles ()
  "Draw the plain shape and `voxmacs-hat-shapes' in `voxmacs-hat-colors'
and `voxmacs-hat-extra-colors', and let the grammar name only those, or
none when `voxmacs-hats' is nil."
  (unless voxmacs-hats--saved
    (setq voxmacs-hats--saved (cons hatty-shapes hatty-colors)))
  (pcase-let ((`(,shapes . ,colors) voxmacs-hats--saved))
    (setq hatty-shapes (seq-filter (lambda (s) (memq (car s) (cons 'default voxmacs-hat-shapes))) shapes)
          hatty-colors (append (seq-remove (lambda (c) (and (memq (car c) '(blue green red pink yellow))
                                                            (not (memq (car c) voxmacs-hat-colors))))
                                           colors)
                               (mapcar (lambda (c) (cons c (intern (format "voxmacs-hat-%s" c))))
                                       voxmacs-hat-extra-colors))))
  (voxmacs-grammar-set-runtime-slot
   "shape" (and voxmacs-hats (seq-filter (lambda (w) (assq (voxmacs-hats--shape w) hatty-shapes))
                                         (voxmacs-grammar--get 'slots 'shape))))
  (voxmacs-grammar-set-runtime-slot
   "color" (and voxmacs-hats (seq-filter (lambda (w) (assq (voxmacs-hats--color w) hatty-colors))
                                         (voxmacs-grammar--get 'slots 'color))))
  (let ((copies (mapcar (lambda (c) (symbol-name (car c))) (voxmacs-grammar--get 'copies))))
    (if voxmacs-hats
        (voxmacs-grammar-unset-runtime-slots copies)
      (dolist (copy copies) (voxmacs-grammar-set-runtime-slot copy nil))))
  (global-hatty-mode -1)
  (when voxmacs-hats
    (global-hatty-mode 1)))

(defun voxmacs-hats-restore-styles ()
  "Give hatty back the shapes and colors it had before voxmacs."
  (when voxmacs-hats--saved
    (setq hatty-shapes (car voxmacs-hats--saved)
          hatty-colors (cdr voxmacs-hats--saved)
          voxmacs-hats--saved nil))
  (voxmacs-grammar-unset-runtime-slots
   (append '("shape" "color") (mapcar (lambda (c) (symbol-name (car c))) (voxmacs-grammar--get 'copies)))))

(defun voxmacs-hats-enable ()
  "Apply voxmacs's hat styles and draw hats in every window, unless
`voxmacs-hats' is nil."
  (voxmacs-hats-apply-styles))

(defun voxmacs-hats-disable ()
  "Stop drawing hats and give hatty back its own styles."
  (global-hatty-mode -1)
  (voxmacs-hats-restore-styles))

(defun voxmacs-hats-clear-screen ()
  "Take the hats off the screen before Emacs exits.
Quitting with a screen full of hat images, as in the tutorial, has frozen
the display."
  (when global-hatty-mode
    (global-hatty-mode -1)
    (when (fboundp 'clear-image-cache) (clear-image-cache t))
    (redisplay t)))

(defvar voxmacs-hats-test-map nil
  "When non-nil, pins hats and bypasses hatty.
A list of (COLOR CHAR POS [BUFFER]), where COLOR is a color name or
\"default\", followed by a shape name for a shaped hat (\"blue fox\"), CHAR a character, POS a buffer position or (LINE . COLUMN)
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
  (if char (eq ch char) (not (memq ch (voxmacs-words-graphemes)))))

(defun voxmacs-hats-resolve (color char &optional shape)
  "Markers (BEG . END) around the token under the COLOR hat of SHAPE (nil
for the plain one) on CHAR, or with CHAR nil on a character without a
spoken word.  The hat may be in any visible window.  Return nil when
there is none."
  (if voxmacs-hats-test-map
      (when-let* ((style (if shape (concat color " " shape) color))
                  (hat (seq-find (pcase-lambda (`(,c ,ch ,m))
                                   (and (equal c style) (voxmacs-hats--matches-p ch char)
                                        (get-buffer-window (marker-buffer m) t)
                                        (< m (with-current-buffer (marker-buffer m) (point-max)))))
                                 (voxmacs-hats--pinned))))
        (voxmacs-hats--token-at (nth 2 hat)))
    (when-let* ((shape (if shape (voxmacs-hats--shape shape) 'default))
                (region (if char (hatty-locate-token char (voxmacs-hats--color color) shape)
                          (voxmacs-hats--special (voxmacs-hats--color color) shape))))
      (cons (copy-marker (car region)) (copy-marker (cdr region))))))

(defun voxmacs-hats-snapshot ()
  "Every hat in a visible window, each (STYLE CHAR BEG . END): STYLE its
spoken color, then its spoken shape unless plain, CHAR its character,
and markers around its token, which move with edits."
  (if voxmacs-hats-test-map
      (cl-loop for (style char m) in (voxmacs-hats--pinned)
               when (get-buffer-window (marker-buffer m) t)
               collect (cons style (cons char (voxmacs-hats--token-at m))))
    (cl-loop for buffer in (delete-dups (mapcar #'window-buffer (window-list-1 nil nil 'visible)))
             nconc (mapcar (lambda (hat)
                             (let ((shape (voxmacs-compat-hat-shape hat))
                                   (region (with-current-buffer buffer (voxmacs-compat-hat-token-region hat))))
                               (cl-list* (string-join
                                       (delq nil (list (string-replace "-" " " (symbol-name (voxmacs-compat-hat-color hat)))
                                                       (unless (eq shape 'default)
                                                         (or (car (rassq shape voxmacs-hats--spoken-shapes))
                                                             (symbol-name shape)))))
                                       " ")
                                      (voxmacs-compat-hat-character hat)
                                      (copy-marker (car region) t) (copy-marker (cdr region)))))
                           (voxmacs-compat-hats buffer)))))

(defun voxmacs-hats-in-snapshot (snapshot style char)
  "Markers (BEG . END) of the STYLE hat on CHAR in SNAPSHOT, as
`voxmacs-hats-snapshot' gives it, or nil.  CHAR nil is a character
without a spoken word."
  (cddr (seq-find (pcase-lambda (`(,s ,ch . ,_)) (and (equal s style) (voxmacs-hats--matches-p ch char)))
                  snapshot)))

(defun voxmacs-hats--special (color shape)
  "Token region of the COLOR hat of SHAPE on a character without a spoken word."
  (when-let* ((hat (seq-find (lambda (hat) (and (eq (voxmacs-compat-hat-color hat) color)
                                                (eq (voxmacs-compat-hat-shape hat) shape)
                                                (voxmacs-hats--matches-p (voxmacs-compat-hat-character hat) nil)))
                             (mapcan #'voxmacs-compat-hats
                                     (delete-dups (mapcar #'window-buffer (window-list-1 nil nil 'visible)))))))
    (voxmacs-compat-hat-token-region hat)))

(defun voxmacs--hat-map ()
  "Hats in the current buffer as (STYLE CHAR [LINE COLUMN]) lists, STYLE
being the color, then the shape unless plain."
  (mapcar (lambda (hat)
            (let ((pos (marker-position (voxmacs-compat-hat-marker hat))))
              (list (if (eq (voxmacs-compat-hat-shape hat) 'default) (symbol-name (voxmacs-compat-hat-color hat))
                      (format "%s %s" (voxmacs-compat-hat-color hat)
                              (or (car (rassq (voxmacs-compat-hat-shape hat) voxmacs-hats--spoken-shapes))
                                  (voxmacs-compat-hat-shape hat))))
                    (string (voxmacs-compat-hat-character hat))
                    (save-excursion (goto-char pos) (vector (line-number-at-pos) (current-column))))))
          (seq-filter (lambda (h) (eq (marker-buffer (voxmacs-compat-hat-marker h)) (current-buffer)))
                      (voxmacs-compat-hats))))

(defun voxmacs-hats--record (dir)
  (voxmacs-record-write dir "hats.json" (json-serialize (vconcat (mapcar #'vconcat (voxmacs--hat-map))))))

(add-hook 'voxmacs-record-functions #'voxmacs-hats--record)

(provide 'voxmacs-hats)
;;; voxmacs-hats.el ends here
