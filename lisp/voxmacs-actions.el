;;; voxmacs-actions.el --- Command executor for voxmacs -*- lexical-binding: t -*-

;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:

;; Runs parsed commands against the selected window's buffer.  Commands
;; may arrive from a process filter, outside the command loop, so undo
;; boundaries, voice undo and the region are handled explicitly.

;;; Code:

(require 'cl-lib)
(require 'pulse)
(require 'cursorfree-core)
(require 'multiple-cursors)
(require 'voxmacs-grammar)
(require 'voxmacs-commands)
(require 'voxmacs-dictate)
(require 'voxmacs-hats)
(require 'voxmacs-scopes)

(defcustom voxmacs-flash-duration 0.15
  "Seconds to highlight a target before a destructive action; 0 disables."
  :type 'number
  :group 'voxmacs)

(defface voxmacs-flash '((t :inherit pulse-highlight-start-face)) "Target flash.")

(defvar-local voxmacs-vocabulary nil
  "Vocabulary used while awake in this buffer, a key of `templates' in the
vocabulary file.  The `code' vocabulary adds scopes such as funk and arg.
nil picks `code' in programming modes and `awake' elsewhere.")

(defun voxmacs-buffer-vocabulary ()
  (or voxmacs-vocabulary (if (derived-mode-p 'prog-mode) 'code 'awake)))

(defvar voxmacs-state 'awake
  "Core listening state: `awake' or `asleep'.")

(defvar voxmacs-state-change-functions nil
  "Functions called with the new state after `voxmacs-state' changes.")

(defvar voxmacs-command-functions nil
  "Functions called with (TEXT RESULT) after each command is handled.
RESULT is `executed', `ignored', `rejected' or `failed'.")

(defvar-local voxmacs--history nil
  "Voice commands that can be undone, newest first.
Each entry is (UNDO-ENTRIES POINT MARK MARK-ACTIVE).")

(defvar-local voxmacs--tick nil
  "`buffer-chars-modified-tick' after the last voice edit or voice undo.")

(defvar voxmacs--queue nil)
(defvar voxmacs--busy nil)

(defun voxmacs-set-state (state)
  (unless (eq state voxmacs-state)
    (setq voxmacs-state state)
    (run-hook-with-args 'voxmacs-state-change-functions state)
    (force-mode-line-update t)))

(defun voxmacs-execute (text)
  "Run command TEXT in the selected window's buffer.
Commands are serialized: one that arrives while a target is flashing
waits its turn."
  (setq voxmacs--queue (append voxmacs--queue (list text)))
  (voxmacs--drain))

(defun voxmacs--drain ()
  (while (and voxmacs--queue (not voxmacs--busy))
    (voxmacs--run (pop voxmacs--queue))))

(defun voxmacs--report (text result &optional fmt &rest args)
  (when fmt (message "voxmacs: %s" (apply #'format fmt args)))
  (run-hook-with-args 'voxmacs-command-functions text result)
  result)

(defun voxmacs--run (text)
  (voxmacs-commands-ensure)
  (with-current-buffer (window-buffer (selected-window))
    (let ((cmd (voxmacs-grammar-parse text (if (eq voxmacs-state 'asleep) 'asleep (voxmacs-buffer-vocabulary)))))
      (pcase cmd
        ('nil (voxmacs--report text (if (eq voxmacs-state 'asleep) 'ignored 'rejected)
                               (unless (eq voxmacs-state 'asleep) "not a command: %S") text))
        (`(:command "wake") (voxmacs-set-state 'awake) (voxmacs--report text 'executed))
        (`(:command "sleep") (voxmacs-set-state 'asleep) (voxmacs--report text 'executed))
        (`(:command "undo") (voxmacs--nope text))
        (`(:command "run" :name ,name)
         (if (active-minibuffer-window)
             (voxmacs--report text 'failed "finish the current prompt first")
           (voxmacs-commands-prompt (voxmacs-commands-lookup name))
           (voxmacs--report text 'executed)))
        (`(:command ,(and key (or "confirm" "cancel")))
         (if (voxmacs-commands-press (if (equal key "confirm") ?\r ?\C-g))
             (voxmacs--report text 'executed)
           (voxmacs--report text 'failed "no prompt to %s" key)))
        (`(:command "dictate" :formatter ,formatter :text ,words)
         (voxmacs--act text 'insert (cons formatter words)))
        (`(:action ,action . ,spec) (voxmacs--run-action text action spec))))))

(defconst voxmacs--needs-content '("take" "chuck" "bring" "move" "swap" "clone")
  "Actions that refuse an empty target.")

(defun voxmacs--run-action (text action spec)
  "Resolve the targets in SPEC, a parsed action plist, and run ACTION."
  (let* ((source (voxmacs--pieces spec))
         (dest-spec (plist-get spec :destination))
         (dest (and dest-spec (voxmacs--pieces dest-spec)))
         (targets (unless (stringp source) (mapcar #'cdr source))))
    (cond
     ((stringp source) (voxmacs--report text 'failed "%s" source))
     ((stringp dest) (voxmacs--report text 'failed "%s" dest))
     ((and (member action voxmacs--needs-content)
           (seq-some (lambda (tg) (let ((r (voxmacs--region tg))) (= (car r) (cdr r)))) targets))
      (voxmacs--report text 'failed "nothing to %s here" action))
     ((equal action "chuck")
      (let ((regions (voxmacs--merge
                      (mapcar (lambda (p) (voxmacs-scopes-removal (car p) (voxmacs--region (cdr p))))
                              source))))
        (voxmacs--act text 'chuck (list (mapcar #'cursorfree-make-target regions)) regions)))
     (t (voxmacs--act text (intern action)
                      (if dest
                          (list targets (plist-get spec :position) (mapcar #'cdr dest))
                        (list targets))
                      (when (member action '("change" "move"))
                        (mapcar #'voxmacs--region targets)))))))

(defun voxmacs--merge (regions)
  "REGIONS in order, joining those that overlap or have only whitespace
between them, so that they are removed as one."
  (let (out)
    (dolist (r (sort (copy-sequence regions) #'car-less-than-car) (nreverse out))
      (if (and out (or (<= (car r) (cdar out))
                       (string-blank-p (buffer-substring (cdar out) (car r)))))
          (setcdr (car out) (max (cdr r) (cdar out)))
        (push (cons (car r) (cdr r)) out)))))

(defun voxmacs--pieces (spec)
  "List of (SCOPE . TARGET), a cursorfree target for each region SPEC
names, or a string saying why there is none.  SCOPE is what decides
the removal of the target."
  (condition-case err
      (mapcan #'voxmacs--item (or (plist-get spec :items) (list spec)))
    (user-error (error-message-string err))))

(defun voxmacs--item (spec)
  "Pieces for one item of a list: a span, or each instance of a scope in it."
  (if-let* ((scope (plist-get spec :every)))
      (let ((span (cddr spec)))
        (mapcan (lambda (anchor)
                  (mapcar (lambda (tg) (cons scope tg))
                          (voxmacs-scopes-every scope anchor
                                                (or (plist-get span :scope) (plist-get span :end)
                                                    (plist-get span :modifier)))))
                (voxmacs--span span)))
    (mapcar (lambda (tg) (cons (plist-get spec :scope) tg)) (voxmacs--span spec))))

(defun voxmacs--span (spec)
  "Targets SPEC names: one per region of its start, through its :end."
  (let ((starts (voxmacs--primitive spec))
        (end (plist-get spec :end)))
    (if (not end)
        starts
      (let ((ends (voxmacs--primitive end)))
        (when (cdr ends) (user-error "a range ends at one place"))
        (mapcar (lambda (start) (cursorfree-past start (car ends))) starts)))))

(defun voxmacs--primitive (spec)
  "Targets for one end of SPEC: a hat or mark, widened by scope and modifier."
  (mapcar (lambda (region)
            (let ((target (voxmacs-scopes-apply (plist-get spec :scope) (cursorfree-make-target region))))
              (pcase (plist-get spec :modifier)
                ("head" (cursorfree-line-left target))
                ("tail" (cursorfree-line-right target))
                (_ target))))
          (voxmacs--mark-regions
           (if (plist-get spec :letter)
               (list :color (plist-get spec :color) :letter (plist-get spec :letter))
             (list :mark (plist-get spec :mark))))))

(defvar-local voxmacs--that nil
  "Marker pairs (BEG . END) around what the last voice command acted on.")

(defun voxmacs--mark-regions (mark)
  "Regions (BEG . END) that MARK names."
  (pcase mark
    (`(:color ,color :letter ,letter)
     (list (or (voxmacs-hats-resolve color (voxmacs-grammar-letter-char letter))
               (user-error "no %s hat on %s" color letter))))
    ('(:mark "this") (voxmacs--this-regions))
    ('(:mark "that")
     (or (mapcar (lambda (m) (cons (marker-position (car m)) (marker-position (cdr m)))) voxmacs--that)
         (user-error "nothing to call that yet")))))

(defun voxmacs--this-regions ()
  "\"This\" at each cursor: its region, else the symbol there, else point."
  (let ((at (lambda (pt mk active)
              (if (and active (/= pt mk))
                  (cons (min pt mk) (max pt mk))
                (save-excursion
                  (goto-char pt)
                  (or (bounds-of-thing-at-point 'symbol) (cons pt pt)))))))
    (sort (cons (funcall at (point) (mark t) (use-region-p))
                (when (bound-and-true-p multiple-cursors-mode)
                  (mapcar (lambda (c)
                            (funcall at (marker-position (overlay-get c 'point))
                                     (marker-position (overlay-get c 'mark))
                                     (overlay-get c 'mark-active)))
                          (mc/all-fake-cursors))))
          #'car-less-than-car)))

(defun voxmacs--region (target)
  (let ((r (cursorfree-region-content-region target)))
    (cons (marker-position (car r)) (marker-position (cdr r)))))

(defun voxmacs--act (text action args &optional flash)
  "Run ACTION on ARGS as one voice command, after highlighting FLASH.
FLASH is a list of regions (BEG . END) about to be removed."
  (if (and flash (> voxmacs-flash-duration 0))
      (let ((buffer (current-buffer))
            (overlays (mapcar (lambda (r)
                                (let ((ov (make-overlay (car r) (cdr r))))
                                  (overlay-put ov 'face 'voxmacs-flash)
                                  ov))
                              flash)))
        (setq voxmacs--busy t)
        (run-at-time voxmacs-flash-duration nil
                     (lambda ()
                       (unwind-protect
                           (when (buffer-live-p buffer)
                             (with-current-buffer buffer
                               (mapc #'delete-overlay overlays)
                               (voxmacs--record text action args)))
                         (setq voxmacs--busy nil)
                         (voxmacs--drain)))))
    (voxmacs--record text action args)))

(defun voxmacs--record (text action args)
  "Run ACTION on ARGS as one undo step and remember it for voice undo."
  (if (eq buffer-undo-list t)
      (voxmacs--report text 'failed "undo is disabled in this buffer")
    (let ((state (list (point) (copy-marker (mark t)) mark-active))
          (group (progn (undo-boundary) (prepare-change-group)))
          (head buffer-undo-list)
          (ok nil))
      (unwind-protect
          (progn
            (activate-change-group group)
            (voxmacs--do action args)
            (setq ok t))
        (if ok (accept-change-group group) (cancel-change-group group)))
      (undo-amalgamate-change-group group)
      (let ((entries (cl-loop for tail on buffer-undo-list
                              until (eq tail head)
                              when (car tail) collect (car tail))))
        (undo-boundary)
        (push (cons entries state) voxmacs--history)
        (setq voxmacs--tick (buffer-chars-modified-tick))
        (voxmacs--report text 'executed)))))

(defun voxmacs--markers (region)
  "Markers around REGION that grow with text inserted at its end."
  (cons (copy-marker (car region)) (copy-marker (cdr region) t)))

(defun voxmacs--do (action args)
  "Run ACTION on ARGS and remember what \"that\" names afterwards.
For `insert', ARGS is (FORMATTER . WORDS); otherwise it is (SOURCES) or
\(SOURCES POSITION DESTINATIONS), lists of cursorfree targets."
  (setq voxmacs--that
        (if (eq action 'insert)
            (list (voxmacs-dictate-insert (car args) (cdr args)))
          (apply #'voxmacs--act-on action args))))

(defun voxmacs--parallel (targets)
  "One cursorfree target for TARGETS, parallel when there are several."
  (if (cdr targets) (make-cursorfree--parallel :targets targets) (car targets)))

(defun voxmacs--act-on (action sources &optional position dests)
  "Run ACTION on SOURCES, or bring them to DESTS.
Return markers around each region \"that\" names afterwards."
  (let ((target (voxmacs--parallel sources))
        (that (mapcar (lambda (s) (voxmacs--markers (voxmacs--region s))) sources)))
    (when (and (memq action '(take front post change drink pour))
               (bound-and-true-p multiple-cursors-mode))
      (multiple-cursors-mode 0))
    (pcase action
      ('take
       (cursorfree-select target)
       (activate-mark)
       (setq deactivate-mark nil))
      ((or 'front 'post)
       (deactivate-mark)
       (cursorfree-on-content-region-cursor-effect target
         (lambda (r) (goto-char (if (eq action 'front) (car r) (cdr r))))))
      ('change (deactivate-mark) (cursorfree-change target))
      ('chuck (save-excursion (cursorfree-delete target)))
      ((or 'bring 'move)
       (setq that (voxmacs--put (voxmacs--joined sources) position (or dests (voxmacs--here))))
       (when (eq action 'move)
         (save-excursion (cursorfree-delete target))))
      ('swap
       (setq that (list (voxmacs--markers (voxmacs--region (car dests)))))
       (cursorfree-swap target (car dests)))
      ('clone
       (setq that (mapcan (lambda (s) (voxmacs--put (cursorfree-get s) "after" (list s))) sources)))
      ((or 'drink 'pour)
       (deactivate-mark)
       (cursorfree-on-content-region-cursor-effect target
         (lambda (r)
           (funcall (if (eq action 'drink) #'cursorfree-drink #'cursorfree-pour)
                    (cursorfree-make-target r))
           (when (derived-mode-p 'prog-mode) (indent-according-to-mode))))
       (setq that (list (voxmacs--markers (cons (point) (point)))))))
    that))

(defun voxmacs--here ()
  "Targets at each cursor, for bringing text to."
  (let ((this (cursorfree-this)))
    (if (cursorfree--parallel-p this) (cursorfree--parallel-targets this) (list this))))

(defun voxmacs--joined (targets)
  "Text of TARGETS, separated as the first one separates its neighbors."
  (mapconcat #'cursorfree-get targets
             (cursorfree-region-post-insertion-string (car targets))))

(defun voxmacs--put (content position dests)
  "Put CONTENT at each of DESTS, replacing it or POSITION \"after\" or
\"before\" it.  Return markers around each copy."
  (mapcar
   (lambda (dest)
     (let* ((dest-region (cursorfree-content-region dest))
            (at (copy-marker (if (equal position "after") (cdr dest-region) (car dest-region))))
            (end (copy-marker at t)))
       (pcase position
         ("after" (cursorfree-put-after dest content))
         ("before" (cursorfree-put-before dest content))
         (_ (cursorfree-put dest content)))
       (if (equal position "after")
           (cons (copy-marker (- end (length content))) end)
         (cons at (copy-marker (+ at (length content)) t)))))
   dests))

(defun voxmacs--nope (text)
  (cond
   ((null voxmacs--history)
    (voxmacs--report text 'failed "nothing to undo"))
   ((/= voxmacs--tick (buffer-chars-modified-tick))
    (voxmacs--report text 'failed "buffer was edited since the last voice command"))
   (t
    (pcase-let ((`(,entries ,pt ,mk ,active) (pop voxmacs--history)))
      (undo-boundary)
      (when entries
        (let ((undo-in-progress t))
          (primitive-undo 1 (copy-sequence entries))))
      (undo-boundary)
      (when (bound-and-true-p multiple-cursors-mode) (multiple-cursors-mode 0))
      (deactivate-mark)
      (set-marker (mark-marker) mk)
      (goto-char pt)
      (when active (activate-mark))
      (setq deactivate-mark nil)
      (setq voxmacs--tick (buffer-chars-modified-tick))
      (voxmacs--report text 'executed)))))

(provide 'voxmacs-actions)
;;; voxmacs-actions.el ends here
