;;; voxmacs-targets.el --- What voice commands act on -*- lexical-binding: t -*-

;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:

;; Resolves parsed targets (hats, marks, ranges, lists, modifiers) into
;; cursorfree targets.  Targets may be in any visible window.  Errors
;; are `user-error's saying why there is nothing to act on.

;;; Code:

(require 'cl-lib)
(require 'cursorfree-core)
(require 'multiple-cursors)
(require 'voxmacs-compat)
(require 'voxmacs-grammar)
(require 'voxmacs-hats)
(require 'voxmacs-scopes)
(require 'voxmacs-modifiers)

(defun voxmacs--yanked (string)
  "STRING as yanking would insert it: through its yank handler and
`yank-transform-functions', without `yank-excluded-properties'."
  (with-temp-buffer
    (insert-for-yank string)
    (buffer-string)))

(defvar voxmacs--marks nil
  "Alist of (NAME . PROPERTIES), what `voxmacs-define-mark' defined.")

(defun voxmacs-define-mark (name &rest properties)
  "Define the mark NAME by PROPERTIES:
  :regions FN       FN, called with BARE as `voxmacs--mark-regions' is,
                    returns marker pairs (BEG . END)
  :read, :write FN  for text outside any buffer: READ, called with the
                    target, returns it and WRITE, called with the text
                    and the target, replaces it
NAME is said as it is, \"chuck NAME\", unless the vocabulary has it; a
name that is a word, but not a mark's, is refused unless :unspoken."
  (let ((slots (voxmacs-grammar-word-slots name)))
    (when (and slots (not (memq 'mark slots)) (not (plist-get properties :unspoken)))
      (user-error "\"%s\" already means something else" name)))
  (setf (alist-get name voxmacs--marks nil nil #'equal) properties))

(defun voxmacs-custom-marks ()
  "The defined marks the vocabulary has no word for."
  (sort (seq-keep (pcase-lambda (`(,name . ,props))
                    (unless (or (plist-get props :unspoken) (voxmacs-grammar-word-slots name)) name))
                  voxmacs--marks)
        #'string<))

(defun voxmacs--store (spec)
  "The properties of SPEC's mark when it holds text outside any buffer."
  (let ((props (alist-get (plist-get spec :mark) voxmacs--marks nil nil #'equal)))
    (and (plist-get props :read) props)))

(defun voxmacs--text-of (spec)
  "The text SPEC stands for when it is not in a buffer: a store, as
yanking it would insert it, or a literal; nil with modifiers."
  (unless (or (plist-get spec :modifiers) (plist-get spec :items) (plist-get spec :end))
    (if-let* ((store (voxmacs--store spec)))
        (voxmacs--yanked (funcall (plist-get store :read) spec))
      (plist-get spec :literal))))

(defun voxmacs--without (spec keys)
  "SPEC without the properties KEYS."
  (cl-loop for (k v) on spec by #'cddr unless (memq k keys) append (list k v)))

(defun voxmacs--infer-its (spec)
  "SPEC with each \"its\" replaced by the mark of the target before it,
in spoken order, as Cursorless infers it: \"bring air after line its\"."
  (let (previous)
    (cl-labels ((primitive (p)
                  (let ((mods (plist-get p :modifiers)))
                    (if (not (seq-find (lambda (m) (equal (plist-get m :type) "its")) mods))
                        (progn (setq previous (voxmacs--mark-of p)) p)
                      (unless previous (user-error "\"its\" needs a target before it"))
                      (append (list :modifiers (seq-remove (lambda (m) (equal (plist-get m :type) "its")) mods))
                              previous
                              (voxmacs--without p '(:modifiers :color :shape :letter :mark :number :literal :window))))))
                (span (p)
                  (let ((start (primitive p)))
                    (if-let* ((end (plist-get p :end)))
                        (plist-put (copy-sequence start) :end (primitive end))
                      start)))
                (target (p)
                  (if-let* ((items (plist-get p :items)))
                      (plist-put (copy-sequence p) :items (mapcar #'span items))
                    (span p))))
      (let ((main (target (voxmacs--without spec '(:destination :position)))))
        (if-let* ((dest (plist-get spec :destination)))
            (append main (list :position (plist-get spec :position) :destination (target dest)))
          main)))))

(defun voxmacs--mark-of (spec)
  (cond ((plist-get spec :letter)
         (append (list :color (plist-get spec :color) :letter (plist-get spec :letter))
                 (when-let* ((shape (plist-get spec :shape))) (list :shape shape))))
        ((plist-get spec :literal) (list :literal (plist-get spec :literal)))
        ((plist-get spec :number) (list :mark (plist-get spec :mark) :number (plist-get spec :number)))
        (t (list :mark (plist-get spec :mark)))))

(defun voxmacs--pieces (spec)
  "Cursorfree targets for the regions SPEC names."
  (mapcan #'voxmacs--span (or (plist-get spec :items) (list spec))))

(defun voxmacs--span (spec)
  "Targets SPEC names: one per region of its start, through its :end.
A leading \"every\" applies to the whole range, and an end without
modifiers takes the start's scopes, as in Cursorless."
  (let ((end (plist-get spec :end))
        (mods (plist-get spec :modifiers)))
    (if (not end)
        (voxmacs--primitive spec)
      (let* ((every (when (equal (plist-get (car mods) :type) "every") (car mods)))
             (mods (if every (cdr mods) mods))
             (starts (voxmacs--primitive (plist-put (copy-sequence spec) :modifiers mods)))
             (ends (voxmacs--primitive
                    (if (plist-get end :modifiers) end
                      (plist-put (copy-sequence end) :modifiers
                                 (seq-filter (lambda (m) (equal (plist-get m :type) "containing")) mods))))))
        (when (cdr ends) (user-error "a range ends at one place"))
        (let ((ranges (mapcan (lambda (start) (voxmacs--range (plist-get spec :range) start (car ends)))
                              starts)))
          (if every (voxmacs-modifiers-apply (list every) ranges) ranges))))))

(defun voxmacs--range (kind start end)
  "Targets from START to END: one through both for \"past\", up to END
for \"until\", and between them for \"between\"; for \"slice\", one on
each line from START's to END's, in START's columns."
  (unless (eq (cursorfree-buffer start) (cursorfree-buffer end))
    (user-error "a range stays in one buffer"))
  (with-current-buffer (cursorfree-buffer start)
    (let ((a (voxmacs-scopes-region start)) (b (voxmacs-scopes-region end)))
      (when (> (car a) (car b)) (cl-rotatef a b))
      (pcase kind
        ("past" (let ((target (cursorfree-past start end)))
                  (setf (cursorfree-region-properties target) (list :explicit t))
                  (list target)))
        ("until" (list (voxmacs-scopes-target (cons (car a) (car b)) :explicit t)))
        ("between" (list (voxmacs-scopes-target (cons (cdr a) (max (cdr a) (car b))) :explicit t)))
        ("slice" (voxmacs--slice (voxmacs-scopes-region start) (voxmacs-scopes-region end)))))))

(defun voxmacs--slice (from to)
  "Targets in FROM's columns on each line from FROM's to TO's, skipping
lines with nothing there."
  (save-excursion
    (let* ((cols (progn (goto-char (car from)) (cons (current-column) (progn (goto-char (cdr from)) (current-column)))))
           (lines (sort (list (line-number-at-pos (car from)) (line-number-at-pos (car to))) #'<))
           out)
      (goto-char (point-min))
      (forward-line (1- (car lines)))
      (dotimes (_ (1+ (- (cadr lines) (car lines))))
        (let* ((beg (progn (move-to-column (car cols)) (point)))
               (end (progn (move-to-column (cdr cols)) (point))))
          (when (< beg end) (push (voxmacs-scopes-target (cons beg end) :explicit t) out)))
        (forward-line 1))
      (nreverse out))))

(declare-function winum-get-window-by-number "winum")
(declare-function flymake-diagnostics "flymake")
(declare-function flymake-diagnostic-beg "flymake")
(declare-function flymake-diagnostic-end "flymake")

(defun voxmacs-window (n)
  "Window number N: winum's when `winum-mode' is on, otherwise counting
from the frame's top left window, as winum does by default."
  (or (if (bound-and-true-p winum-mode)
          (winum-get-window-by-number n)
        (nth (1- n) (window-list nil 'no-mini (frame-first-window))))
      (user-error "No window %d" n)))

(defun voxmacs--primitive (spec)
  "Targets for one end of SPEC: a hat or mark, changed by its modifiers,
in window :window when SPEC numbers one."
  (if-let* ((n (plist-get spec :window)))
      (with-selected-window (voxmacs-window n)
        (voxmacs--primitive (plist-put (copy-sequence spec) :window nil)))
    (voxmacs--primitive-here spec)))

(defun voxmacs--primitive-here (spec)
  (voxmacs-modifiers-apply
   (plist-get spec :modifiers)
   (if (plist-get spec :number)
       (list (voxmacs-scopes-apply "line" (cursorfree-make-target (voxmacs--line-mark spec))))
     (mapcar (lambda (region) (cursorfree-make-target region))
             (voxmacs--mark-regions (voxmacs--mark-of spec) (plist-get spec :modifiers))))))

(defun voxmacs--line-mark (spec)
  "Markers at the start of the line SPEC's line mark names: \"row\" a
visible line by its number modulo 100, \"long row\" by its number, and
\"up\" and \"down\" counting from the cursor's."
  (let* ((n (plist-get spec :number))
         (line (pcase (plist-get spec :mark)
                 ("row" (let* ((first (line-number-at-pos (window-start)))
                               (guess (+ (- first (% first 100)) n)))
                          (when (< guess first) (setq guess (+ guess 100)))
                          (if (<= guess (line-number-at-pos (window-end nil t))) guess
                            (user-error "No visible row %d" n))))
                 ("long row" n)
                 ("up" (- (line-number-at-pos) n))
                 ("down" (+ (line-number-at-pos) n)))))
    (save-excursion
      (goto-char (point-min))
      (unless (and (> line 0) (zerop (forward-line (1- line))))
        (user-error "No line %d" line))
      (cons (point-marker) (point-marker)))))

(defvar voxmacs--chain-hats nil
  "(HAT . MARKERS) for the hats of the running chain of commands, where
they were when it was heard; HAT is (COLOR LETTER SHAPE).")

(defvar voxmacs--that nil
  "Marker pairs (BEG . END) around what the last voice command acted on.")

(defvar voxmacs--source nil
  "Marker pairs (BEG . END) around the sources of the last bring, move,
swap or clone.")

(defun voxmacs--mark-regions (mark &optional bare)
  "Marker pairs (BEG . END) for the regions MARK names.
With BARE, \"this\" without a selection is the cursor itself, for a
modifier to widen, rather than the symbol there."
  (pcase mark
    (`(:color ,color :letter ,letter . ,shape)
     (let ((name (string-join (delq nil (list color (plist-get shape :shape))) " ")))
       (list (if-let* ((heard (cdr (assoc (list color letter (plist-get shape :shape)) voxmacs--chain-hats))))
                 ;; Where the hat was when the chain was heard.
                 (if (and (marker-buffer (car heard))
                          (get-buffer-window (marker-buffer (car heard)) 'visible)
                          (< (car heard) (cdr heard)))
                     (cons (copy-marker (car heard)) (copy-marker (cdr heard)))
                   (user-error "the %s hat on %s is gone" name letter))
               (or (voxmacs-hats-resolve color (voxmacs-grammar-letter-char letter) (plist-get shape :shape))
                   (user-error "no %s hat on %s" name letter))))))
    (`(:mark ,name . ,_)
     (funcall (or (plist-get (alist-get name voxmacs--marks nil nil #'equal) :regions)
                  (user-error "%s is not in a buffer" name))
              bare))
    (`(:literal ,literal) (list (voxmacs--nearest literal)))))

(voxmacs-define-mark "this"
  :regions (lambda (bare)
             (mapcar (lambda (r) (cons (copy-marker (car r)) (copy-marker (cdr r)))) (voxmacs--this-regions bare))))
(voxmacs-define-mark "that" :regions (lambda (_) (voxmacs--live voxmacs--that "that")))
(voxmacs-define-mark "source" :regions (lambda (_) (voxmacs--live voxmacs--source "source")))
(voxmacs-define-mark "nothing" :regions #'ignore)
(voxmacs-define-mark "clip"
  :read (lambda (_) (or (ignore-errors (current-kill 0 t)) (user-error "The kill ring is empty")))
  :write (lambda (text _) (kill-new text)))
(voxmacs-define-mark "primary"
  :read (lambda (_) (or (ignore-errors (gui-get-primary-selection)) (user-error "No primary selection")))
  :write (lambda (text _) (gui-set-selection 'PRIMARY text)))
(voxmacs-define-mark "register"
  :unspoken t
  :read (lambda (spec)
          (let ((register (voxmacs-grammar-letter-char (plist-get spec :letter))))
            (pcase (get-register register)
              ((and (pred stringp) text) text)
              ('nil (user-error "Register %c is empty" register))
              (_ (user-error "Register %c holds no text" register)))))
  :write (lambda (text spec) (set-register (voxmacs-grammar-letter-char (plist-get spec :letter)) text)))
(voxmacs-define-mark "mark"
  :regions (lambda (_) (let ((m (or (mark t) (user-error "No mark set")))) (list (cons (copy-marker m) (copy-marker m))))))
(voxmacs-define-mark "yank"
  :regions (lambda (_) (list (voxmacs--nearest (or (ignore-errors (current-kill 0 t)) (user-error "Nothing yanked yet"))))))
(voxmacs-define-mark "match"
  :regions (lambda (_) (list (voxmacs--nearest (or (car (if isearch-regexp regexp-search-ring search-ring))
                                                  (user-error "Nothing searched yet"))
                                              isearch-regexp))))
(voxmacs-define-mark "problem" :regions (lambda (_) (list (voxmacs--diagnostic))))

(defun voxmacs--diagnostic ()
  "Markers around Flymake's diagnostic at point, or on the cursor's line."
  (let ((diag (and (bound-and-true-p flymake-mode)
                   (or (car (flymake-diagnostics (point)))
                       (car (flymake-diagnostics (line-beginning-position) (line-end-position)))))))
    (unless diag (user-error "No error here"))
    (cons (copy-marker (flymake-diagnostic-beg diag)) (copy-marker (flymake-diagnostic-end diag)))))

(defun voxmacs--live (regions name)
  "Copies of REGIONS whose buffers are live, or an error naming NAME."
  (or (mapcan (lambda (m) (when (marker-buffer (car m)) (list (cons (copy-marker (car m)) (copy-marker (cdr m))))))
              regions)
      (user-error "nothing to call %s yet" name)))

(defun voxmacs--nearest (string &optional regexp)
  "Markers around the occurrence of STRING nearest point, a REGEXP when
that is non-nil."
  (save-excursion
    (let* ((pt (point))
           (found (lambda (search)
                    (and (funcall search string nil t) (< (match-beginning 0) (match-end 0))
                         (cons (match-beginning 0) (match-end 0)))))
           (after (funcall found (if regexp #'re-search-forward #'search-forward)))
           (before (progn (goto-char (if regexp pt (min (point-max) (+ pt (length string)))))
                          (funcall found (if regexp #'re-search-backward #'search-backward))))
           (at (cond ((not (and after before)) (or after before))
                     ((<= (- (car after) pt) (- pt (car before))) after)
                     (t before))))
      (unless at (user-error "no %S here" string))
      (cons (copy-marker (car at)) (copy-marker (cdr at))))))

(defun voxmacs--this-regions (&optional bare)
  "\"This\" at each cursor: its region, else the symbol there unless
BARE, else point."
  (let ((at (lambda (pt mk active)
              (if (and active (/= pt mk))
                  (cons (min pt mk) (max pt mk))
                (save-excursion
                  (goto-char pt)
                  (or (unless bare (bounds-of-thing-at-point 'symbol)) (cons pt pt)))))))
    (sort (cons (funcall at (point) (mark t) (use-region-p))
                (when (bound-and-true-p multiple-cursors-mode)
                  (mapcar (lambda (c) (apply at c)) (voxmacs-compat-fake-cursors))))
          #'car-less-than-car)))

(defun voxmacs--region (target)
  (let ((r (cursorfree-region-content-region target)))
    (cons (copy-marker (car r)) (copy-marker (cdr r)))))

(defun voxmacs--here ()
  "Targets at each cursor, for bringing text to."
  (let ((this (cursorfree-this)))
    (or (voxmacs-compat-parallel-targets this) (list this))))

(defun voxmacs--joined (targets)
  "Text of TARGETS, separated as the first one separates its neighbors."
  (mapconcat #'cursorfree-get targets
             (cursorfree-region-post-insertion-string (car targets))))

(defun voxmacs--parallel (targets)
  "One cursorfree target for TARGETS, parallel when there are several."
  (if (cdr targets) (voxmacs-compat-parallel targets) (car targets)))

(provide 'voxmacs-targets)
;;; voxmacs-targets.el ends here
