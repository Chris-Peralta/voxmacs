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
        (`(:action ,action :scope ,scope . ,mark)
         (let ((region (voxmacs--mark-region mark)))
           (when (consp region)
             (setq region (condition-case err
                              (voxmacs--region (voxmacs-scopes-apply scope (cursorfree-make-target region)))
                            (user-error (cadr err)))))
           (cond ((stringp region) (voxmacs--report text 'failed "%s" region))
                 ((and (= (car region) (cdr region)) (member action '("take" "chuck" "bring")))
                  (voxmacs--report text 'failed "nothing to %s here" action))
                 (t (voxmacs--act text (intern action)
                                  (if (equal action "chuck")
                                      (voxmacs-scopes-removal scope region)
                                    region))))))))))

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

(defun voxmacs--act (text action target)
  (if (and (memq action '(chuck change)) (> voxmacs-flash-duration 0))
      (let ((buffer (current-buffer))
            (ov (make-overlay (car target) (cdr target))))
        (overlay-put ov 'face 'voxmacs-flash)
        (setq voxmacs--busy t)
        (run-at-time voxmacs-flash-duration nil
                     (lambda ()
                       (unwind-protect
                           (when (buffer-live-p buffer)
                             (with-current-buffer buffer
                               (let ((target (cons (overlay-start ov) (overlay-end ov))))
                                 (delete-overlay ov)
                                 (voxmacs--record text action target))))
                         (setq voxmacs--busy nil)
                         (voxmacs--drain)))))
    (voxmacs--record text action target)))

(defun voxmacs--record (text action target)
  "Run ACTION on TARGET as one undo step and remember it for voice undo."
  (if (eq buffer-undo-list t)
      (voxmacs--report text 'failed "undo is disabled in this buffer")
    (let ((state (list (point) (copy-marker (mark t)) mark-active))
          (group (progn (undo-boundary) (prepare-change-group)))
          (head buffer-undo-list)
          (ok nil))
      (unwind-protect
          (progn
            (activate-change-group group)
            (voxmacs--do action target)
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

(defun voxmacs--do (action region)
  "Run ACTION on REGION and remember what \"that\" names afterwards.
For `insert', REGION is (FORMATTER . WORDS) instead."
  (if (eq action 'insert)
      (setq voxmacs--that (voxmacs-dictate-insert (car region) (cdr region)))
    (voxmacs--act-on-region action region)))

(defun voxmacs--act-on-region (action region)
  (let ((target (cursorfree-make-target region))
        (that (cons (copy-marker (car region)) (copy-marker (cdr region) t))))
    (pcase action
      ('take
       (cursorfree-select target)
       (activate-mark)
       (setq deactivate-mark nil))
      ('pre (deactivate-mark) (goto-char (car region)))
      ('post (deactivate-mark) (goto-char (cdr region)))
      ('change (deactivate-mark) (cursorfree-change target))
      ('chuck (save-excursion (cursorfree-delete target)))
      ('bring
       (let ((at (if (use-region-p) (region-beginning) (point)))
             (to (if (use-region-p) (region-end) (point))))
         (setq that (cons (copy-marker at) (copy-marker to t)))
         (cursorfree-bring-here target))))
    (setq voxmacs--that that)))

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
