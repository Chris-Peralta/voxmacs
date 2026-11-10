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
  (let* ((source (voxmacs--target spec))
         (dest-spec (plist-get spec :destination))
         (dest (and dest-spec (voxmacs--target dest-spec))))
    (cond
     ((stringp source) (voxmacs--report text 'failed "%s" source))
     ((stringp dest) (voxmacs--report text 'failed "%s" dest))
     ((and (member action voxmacs--needs-content)
           (let ((r (cursorfree-content-region source))) (= (car r) (cdr r))))
      (voxmacs--report text 'failed "nothing to %s here" action))
     ((equal action "chuck")
      (let ((region (voxmacs-scopes-removal (plist-get spec :scope) (voxmacs--region source))))
        (voxmacs--act text 'chuck (list (cursorfree-make-target region)) region)))
     (t (voxmacs--act text (intern action)
                      (if dest
                          (list source (plist-get spec :position) dest)
                        (list source))
                      (when (member action '("change" "move"))
                        (voxmacs--region source)))))))

(defun voxmacs--target (spec)
  "Cursorfree target that SPEC names, or a string saying why there is none.
A range covers SPEC through its :end."
  (let ((start (voxmacs--primitive spec))
        (end (and (plist-get spec :end) (voxmacs--primitive (plist-get spec :end)))))
    (cond ((stringp start) start)
          ((stringp end) end)
          (end (cursorfree-past start end))
          (t start))))

(defun voxmacs--primitive (spec)
  "Target for one end of SPEC: a hat or mark, widened by scope and modifier."
  (let ((region (voxmacs--mark-region
                 (if (plist-get spec :letter)
                     (list :color (plist-get spec :color) :letter (plist-get spec :letter))
                   (list :mark (plist-get spec :mark))))))
    (if (stringp region)
        region
      (condition-case err
          (let ((target (voxmacs-scopes-apply (plist-get spec :scope) (cursorfree-make-target region))))
            (pcase (plist-get spec :modifier)
              ("head" (cursorfree-line-left target))
              ("tail" (cursorfree-line-right target))
              (_ target)))
        (user-error (cadr err))))))

(defvar-local voxmacs--that nil
  "Markers (BEG . END) around what the last voice command acted on.")

(defun voxmacs--mark-region (mark)
  "Region (BEG . END) that MARK names, or a string saying why there is none."
  (pcase mark
    (`(:color ,color :letter ,letter)
     (or (voxmacs-hats-resolve color (voxmacs-grammar-letter-char letter))
         (format "no %s hat on %s" color letter)))
    ('(:mark "this")
     (cond ((use-region-p) (cons (region-beginning) (region-end)))
           ((bounds-of-thing-at-point 'symbol))
           (t (cons (point) (point)))))
    ('(:mark "that")
     (if voxmacs--that
         (cons (marker-position (car voxmacs--that)) (marker-position (cdr voxmacs--that)))
       "nothing to call that yet"))))

(defun voxmacs--region (target)
  (let ((r (cursorfree-region-content-region target)))
    (cons (marker-position (car r)) (marker-position (cdr r)))))

(defun voxmacs--act (text action args &optional flash)
  "Run ACTION on ARGS as one voice command, after highlighting FLASH.
FLASH is a region (BEG . END) about to be removed, or nil."
  (if (and flash (> voxmacs-flash-duration 0))
      (let ((buffer (current-buffer))
            (ov (make-overlay (car flash) (cdr flash))))
        (overlay-put ov 'face 'voxmacs-flash)
        (setq voxmacs--busy t)
        (run-at-time voxmacs-flash-duration nil
                     (lambda ()
                       (unwind-protect
                           (when (buffer-live-p buffer)
                             (with-current-buffer buffer
                               (delete-overlay ov)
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
For `insert', ARGS is (FORMATTER . WORDS); otherwise it is (TARGET) or
\(SOURCE POSITION DESTINATION) of cursorfree targets."
  (setq voxmacs--that
        (if (eq action 'insert)
            (voxmacs-dictate-insert (car args) (cdr args))
          (apply #'voxmacs--act-on action args))))

(defun voxmacs--act-on (action target &optional position dest)
  "Run ACTION on TARGET, or TARGET to DEST.  Return what \"that\" names."
  (let ((that (voxmacs--markers (cursorfree-content-region target))))
    (pcase action
      ('take
       (cursorfree-select target)
       (activate-mark)
       (setq deactivate-mark nil))
      ('pre (deactivate-mark) (goto-char (car that)))
      ('post (deactivate-mark) (goto-char (cdr that)))
      ('change (deactivate-mark) (cursorfree-change target))
      ('chuck (save-excursion (cursorfree-delete target)))
      ((or 'bring 'move)
       (setq that (voxmacs--put target position (or dest (cursorfree-this))))
       (when (eq action 'move)
         (save-excursion (cursorfree-delete target))))
      ('swap
       (setq that (voxmacs--markers (cursorfree-content-region dest)))
       (cursorfree-swap target dest))
      ('clone (setq that (voxmacs--put target "after" target)))
      ((or 'drink 'pour)
       (deactivate-mark)
       (if (eq action 'drink) (cursorfree-drink target) (cursorfree-pour target))
       (when (derived-mode-p 'prog-mode) (indent-according-to-mode))
       (setq that (voxmacs--markers (cons (point) (point))))))
    that))

(defun voxmacs--put (source position dest)
  "Copy SOURCE to DEST, replacing it or POSITION \"after\" or \"before\" it.
Return markers around the copy."
  (let* ((content (cursorfree-get source))
         (dest-region (cursorfree-content-region dest))
         (at (copy-marker (if (equal position "after") (cdr dest-region) (car dest-region))))
         (end (copy-marker at t)))
    (pcase position
      ("after" (cursorfree-put-after dest content))
      ("before" (cursorfree-put-before dest content))
      (_ (cursorfree-put dest content)))
    (if (equal position "after")
        (cons (copy-marker (- end (length content))) end)
      (cons at (copy-marker (+ at (length content)) t)))))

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
      (deactivate-mark)
      (set-marker (mark-marker) mk)
      (goto-char pt)
      (when active (activate-mark))
      (setq deactivate-mark nil)
      (setq voxmacs--tick (buffer-chars-modified-tick))
      (voxmacs--report text 'executed)))))

(provide 'voxmacs-actions)
;;; voxmacs-actions.el ends here
