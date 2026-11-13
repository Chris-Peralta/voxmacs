;;; voxmacs-actions.el --- Command executor for voxmacs -*- lexical-binding: t -*-

;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:

;; Runs parsed commands from the selected window's buffer.  Targets may
;; be in any visible window: edits happen there without moving focus,
;; while actions that place the cursor select the target's window.
;; Commands may arrive from a process filter, outside the command loop,
;; so undo boundaries, voice undo and the region are handled explicitly.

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
(require 'voxmacs-modifiers)
(require 'voxmacs-languages)

(defcustom voxmacs-flash-duration 0.15
  "Seconds to highlight a target before a destructive action; 0 disables."
  :type 'number
  :group 'voxmacs)

(defface voxmacs-flash '((t :inherit pulse-highlight-start-face)) "Target flash.")

(defvar-local voxmacs-vocabulary nil
  "Vocabulary used while awake in this buffer, a key of `templates' in the
vocabulary file.  The `code' vocabulary adds scopes such as funk and arg.
nil picks `code' in programming modes, wherever a tree-sitter parser is
active, under a forced language and in Org and Markdown buffers with code
blocks, and `awake' elsewhere.")

(defun voxmacs-buffer-vocabulary ()
  (or voxmacs-vocabulary
      (if (or (derived-mode-p 'prog-mode) (voxmacs-scopes--treesit-p) (voxmacs-languages-code-p)) 'code 'awake)))

(defun voxmacs-awake-vocabulary ()
  "The vocabulary while awake: that of the selected window's buffer, or
`code' when another visible window shows code, since hats there can be
targets.  A prompt keeps the vocabulary of the window it was opened from."
  (with-current-buffer (window-buffer (or (minibuffer-selected-window) (selected-window)))
    (let ((own (voxmacs-buffer-vocabulary)))
      (if (and (eq own 'awake) (not voxmacs-vocabulary)
               (seq-some (lambda (w) (with-current-buffer (window-buffer w) (eq (voxmacs-buffer-vocabulary) 'code)))
                         (window-list-1 nil 'nomini 'visible)))
          'code
        own))))

(defvar voxmacs-vocabulary-change-hook nil
  "Hook run when a buffer's vocabulary may have changed, as after
\"force <language>\".")

(defvar voxmacs-state 'awake
  "Core listening state: `awake' or `asleep'.")

(defvar voxmacs-speech-mode 'command
  "What awake speech is taken as, as in Talon: `command' (commands only),
`dictation' (everything typed but dictation mode's commands) or `mixed'
\(commands, and anything else typed).")

(defvar voxmacs-dictation-available t
  "Nil when the helper has no dictation model, which dictation needs.")

(defvar voxmacs-state-change-functions nil
  "Functions called with the new state after `voxmacs-state' or
`voxmacs-speech-mode' changes.")

(defun voxmacs-listening-vocabulary ()
  "The vocabulary for the current state and speech mode."
  (cond ((eq voxmacs-state 'asleep) 'asleep)
        ((eq voxmacs-speech-mode 'dictation) 'dictation)
        ((eq voxmacs-speech-mode 'mixed)
         (if (eq (voxmacs-awake-vocabulary) 'code) 'mixed-code 'mixed))
        (t (voxmacs-awake-vocabulary))))

(defvar voxmacs--recent nil
  "Phrases typed in dictation, newest first.")

(defvar voxmacs-command-functions nil
  "Functions called with (TEXT RESULT) after each command is handled.
RESULT is `executed', `ignored', `rejected' or `failed'.")

(defvar voxmacs--history nil
  "Voice commands that can be undone, newest first, in every buffer.
Each entry is (WINDOW . CHANGES): the window selected before the
command, and for each buffer it touched (BUFFER UNDO-ENTRIES POINT MARK
MARK-ACTIVE BUFFER-WINDOW).")

(defvar voxmacs--redo nil
  "Voice commands \"scratch that\" undid, newest first, as in
`voxmacs--history', for \"redo that\".  A new voice command clears it.")

(defconst voxmacs--history-length 100)

(defvar-local voxmacs--tick nil
  "`buffer-chars-modified-tick' after the last voice edit or voice undo.")

(defvar voxmacs--last-command nil
  "Text of the last command that \"repeat that\" would run again.")

(defvar voxmacs--macro nil
  "Commands of the last voice macro, in order.")

(defvar voxmacs--recording nil
  "Commands recorded since \"macro record\", newest first, or nil when
not recording.  Recording starts with the list (record).")

(defvar voxmacs--macros nil
  "Saved voice macros: (SPOKEN-NAME . COMMANDS).")

(defcustom voxmacs-abbreviations nil
  "Abbreviations \"brief <spoken>\" types, as (SPOKEN . TEXT), added to
and overriding those in `voxmacs-vocabulary-file'."
  :type '(alist :key-type string :value-type string)
  :group 'voxmacs
  :initialize #'custom-initialize-reset
  :set (lambda (symbol value)
         (set-default symbol value)
         (voxmacs-grammar-set-runtime-slot
          "abbreviation" (delete-dups (append (mapcar #'car value)
                                              (mapcar (lambda (a) (symbol-name (car a)))
                                                      (voxmacs-grammar--get 'abbreviations)))))))

(defvar voxmacs--queue nil)
(defvar voxmacs--busy nil)

(defun voxmacs-set-state (state)
  (unless (eq state voxmacs-state)
    (setq voxmacs-state state)
    (run-hook-with-args 'voxmacs-state-change-functions state)
    (force-mode-line-update t)))

(defun voxmacs-set-speech-mode (mode)
  "Take awake speech as MODE says: `command', `dictation' or `mixed'."
  (unless (or (eq mode 'command) voxmacs-dictation-available)
    (user-error "%s mode needs the dictation model; see the README" mode))
  (unless (eq mode voxmacs-speech-mode)
    (setq voxmacs-speech-mode mode voxmacs-dictate-next nil)
    (run-hook-with-args 'voxmacs-state-change-functions voxmacs-state)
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
    (let ((cmd (voxmacs-grammar-parse text (voxmacs-listening-vocabulary))))
      (pcase cmd
        ('nil (voxmacs--report text (if (eq voxmacs-state 'asleep) 'ignored 'rejected)
                               (unless (eq voxmacs-state 'asleep) "not a command: %S") text))
        (`(:command "wake") (voxmacs-set-state 'awake) (voxmacs--report text 'executed))
        (`(:command "sleep") (voxmacs-set-state 'asleep) (voxmacs--report text 'executed))
        (`(:command "undo") (voxmacs--replay text 'voxmacs--history 'voxmacs--redo "undo"))
        (`(:command "redo") (voxmacs--replay text 'voxmacs--redo 'voxmacs--history "redo"))
        (`(:command "drop") (voxmacs--report text 'ignored))
        (`(:command "repeat" :count ,n) (voxmacs--repeat text n))
        (`(:command "type" :text ,string) (voxmacs--act text 'type string))
        (`(:command "brief" :name ,spoken)
         (voxmacs--act text 'type (or (cdr (assoc spoken voxmacs-abbreviations))
                                      (alist-get (intern spoken) (voxmacs-grammar--get 'abbreviations)))))
        (`(:command "macro" :name ,name . ,rest) (voxmacs--macro-command text name (plist-get rest :text)))
        (`(:command "pair" :name ,name) (voxmacs--act text 'pair name))
        (`(:command "key" :keys ,keys)
         (setq unread-command-events (append unread-command-events (mapcar #'voxmacs-commands-key keys)))
         (voxmacs--report text 'executed))
        (`(:command "run" :name ,name)
         (if (active-minibuffer-window)
             (voxmacs--report text 'failed "finish the current prompt first")
           (voxmacs-commands-prompt (voxmacs-commands-lookup name))
           (voxmacs--report text 'executed)))
        (`(:command ,(and key (or "confirm" "cancel")))
         (if (voxmacs-commands-press (if (equal key "confirm") ?\r ?\C-g))
             (voxmacs--report text 'executed)
           (voxmacs--report text 'failed "no prompt to %s" key)))
        (`(:command "force" :language ,spoken) (voxmacs--force text spoken))
        (`(:command "clear") (voxmacs--force text nil))
        (`(:command "dictate" :formatter ,formatter :text ,words)
         (voxmacs--act text 'insert (cons formatter words)))
        (`(:command "mode" :name ,mode)
         (condition-case err
             (progn (voxmacs-set-speech-mode (intern mode)) (voxmacs--report text 'executed))
           (user-error (voxmacs--report text 'failed "%s" (error-message-string err)))))
        (`(:command "prose" :text ,words) (voxmacs--act text 'prose (cons words nil)))
        (`(:command "spell" :formatter ,formatter :text ,letters)
         (voxmacs--act text 'prose (cons (if formatter (voxmacs-dictate-format formatter letters) letters) t)))
        (`(:command "next" :name ,how) (setq voxmacs-dictate-next how) (voxmacs--report text 'executed))
        (`(:command "reformat" :name ,how) (voxmacs--reformat text how))
        (`(:command ,(and verb (or "go" "select" "delete")) :name ,direction :count ,n :unit ,unit)
         (voxmacs--motion text verb direction n unit))
        (`(:command "erase")
         (if (use-region-p)
             (voxmacs--act text 'type "")
           (voxmacs--report text 'failed "nothing selected")))
        (`(:command "reselect") (voxmacs--run-action text "take" '(:modifiers nil :mark "that")))
        (`(:command "format" :formatter ,formatter)
         (if (use-region-p)
             (voxmacs--act text 'type (voxmacs-dictate-format
                                       formatter (voxmacs-dictate-unformat
                                                  (buffer-substring-no-properties (region-beginning) (region-end)))))
           (voxmacs--report text 'failed "nothing selected")))
        (`(:command "recent" :name ,verb :count ,n) (voxmacs--recent-command text verb n))
        (`(:command "split" :name ,name :count ,n) (voxmacs--windows text (voxmacs--split-function name n)))
        (`(:command "tab" :name ,name)
         (voxmacs--windows text (pcase name ("next" #'tab-next) ("previous" #'tab-previous)
                                       ("close" #'tab-close) ("open" #'tab-new))))
        (`(:command ,(or "vocab" "replace") :text ,spoken)
         (if (not (use-region-p))
             (voxmacs--report text 'failed "select the word first")
           (let ((written (buffer-substring-no-properties (region-beginning) (region-end))))
             (voxmacs-dictate-add-replacement (or spoken (voxmacs-dictate-unformat written)) written)
             (voxmacs--report text 'executed))))
        (`(:action ,action . ,spec) (voxmacs--run-action text action spec)))
      (unless (member (plist-get cmd :command) '(nil "repeat" "drop" "wake" "sleep" "macro" "mode" "recent"))
        (setq voxmacs--last-command text)
        (when voxmacs--recording (push text voxmacs--recording))))))

(defcustom voxmacs-split-resize-lines 5
  "Lines or columns \"split grow\" and \"split shrink\" take without a number."
  :type 'natnum
  :group 'voxmacs)

(defun voxmacs--split-function (name n)
  "What \"split NAME\" does, N its number if spoken."
  (let ((lines (or n voxmacs-split-resize-lines)))
    (pcase name
      ("right" (lambda () (select-window (split-window-right))))
      ("down" (lambda () (select-window (split-window-below))))
      ("next" (lambda () (other-window 1)))
      ("last" (lambda () (other-window -1)))
      ("solo" #'delete-other-windows)
      ("max" #'maximize-window)
      ("rebalance" #'balance-windows)
      ("grow" (lambda () (enlarge-window lines (window-full-height-p))))
      ("shrink" (lambda () (shrink-window lines (window-full-height-p))))
      ("go" (lambda () (select-window (voxmacs-window n)))))))

(defun voxmacs--windows (text f)
  "Call F, a window or tab command, reporting its errors as a failure."
  (condition-case err
      (progn (funcall f) (voxmacs--report text 'executed))
    (error (voxmacs--report text 'failed "%s" (error-message-string err)))))

(defun voxmacs--macro-command (text name macro)
  "Record, stop, play or save a voice macro; MACRO names a saved one."
  (pcase name
    ("record" (setq voxmacs--recording (list 'record)) (voxmacs--report text 'executed))
    ("stop"
     (if (not voxmacs--recording)
         (voxmacs--report text 'failed "not recording a macro")
       (setq voxmacs--macro (cdr (reverse voxmacs--recording)) voxmacs--recording nil)
       (voxmacs--report text 'executed)))
    ("play"
     (if-let* ((commands (if macro (cdr (assoc macro voxmacs--macros)) voxmacs--macro)))
         (progn (setq voxmacs--queue (append commands voxmacs--queue))
                (voxmacs--report text 'executed))
       (voxmacs--report text 'failed "no macro to play")))
    ("save"
     (if (not voxmacs--macro)
         (voxmacs--report text 'failed "no macro to save")
       (setf (alist-get macro voxmacs--macros nil nil #'equal) voxmacs--macro)
       (voxmacs-grammar-set-runtime-slot "macro" (mapcar #'car voxmacs--macros))
       (voxmacs--report text 'executed)))))

(defun voxmacs--motion (text verb direction n unit)
  "Move point, extend the selection or delete, as VERB says, N UNITs
toward DIRECTION; or go to the line's start or end.  Deleting takes the
selection too, as Talon extends it and then deletes."
  (let* ((n (or n 1))
         (target (save-excursion
                   (pcase (list direction unit)
                     ('("line start" nil) (beginning-of-line))
                     ('("line end" nil) (end-of-line))
                     (`(,_ "line") (let ((column (current-column)))
                                     (forward-line (if (equal direction "up") (- n) n))
                                     (move-to-column column)))
                     (`(,_ "word") (forward-word (if (equal direction "left") (- n) n)))
                     (`(,_ "char") (goto-char (max (point-min) (min (point-max) (+ (point) (if (equal direction "left") (- n) n)))))))
                   (point))))
    (pcase verb
      ("go" (deactivate-mark) (goto-char target) (voxmacs--report text 'executed))
      ("select"
       (unless (use-region-p) (push-mark (point) t))
       (goto-char target)
       (activate-mark)
       (setq deactivate-mark nil)
       (voxmacs--report text 'executed))
      ("delete"
       (let ((from (if (use-region-p) (mark) (point))))
         (voxmacs--act text 'erase (cons (min from target) (max from target))))))))

(defun voxmacs--recent-command (text verb n)
  "List the recent phrases, or type or copy the Nth newest."
  (let ((phrase (and n (nth (1- n) voxmacs--recent))))
    (cond
     ((equal verb "list")
      (if voxmacs--recent
          (voxmacs--report text 'executed "%s"
                           (string-join (seq-map-indexed (lambda (p i) (format "%d: %s" (1+ i) p))
                                                         (seq-take voxmacs--recent 10))
                                        "  "))
        (voxmacs--report text 'failed "nothing dictated yet")))
     ((not phrase) (voxmacs--report text 'failed "no phrase %d" n))
     ((equal verb "copy") (kill-new phrase) (voxmacs--report text 'executed))
     (t (voxmacs--act text 'prose (cons phrase t))))))

(defun voxmacs--repeat (text n)
  "Run the last command N more times."
  (if (not voxmacs--last-command)
      (voxmacs--report text 'failed "nothing to repeat")
    (setq voxmacs--queue (append (make-list n voxmacs--last-command) voxmacs--queue))
    (voxmacs--report text 'executed)))

(defun voxmacs--force (text spoken)
  "Force the language SPOKEN names in the selected buffer, or with nil
go back to its major mode's."
  (let ((name (and spoken (voxmacs-grammar-language spoken))))
    (if (and name (not (voxmacs-languages-mode name)))
        (voxmacs--report text 'failed "no mode for %s here" spoken)
      (with-current-buffer (window-buffer (or (minibuffer-selected-window) (selected-window)))
        (setq voxmacs-language name))
      (run-hooks 'voxmacs-vocabulary-change-hook)
      (voxmacs--report text 'executed))))

(defconst voxmacs--needs-content '("take" "chuck" "bring" "move" "swap" "clone")
  "Actions that refuse an empty target.")

(defconst voxmacs--cursor-actions '("take" "front" "post" "change" "drink" "pour")
  "Actions that leave cursors on their targets, in the targets' window.")

(defun voxmacs--text-of (spec)
  "The text SPEC stands for when it is not in a buffer: the kill ring
\(\"clip\"), the primary selection, or a literal without modifiers."
  (unless (or (plist-get spec :modifiers) (plist-get spec :items) (plist-get spec :end))
    (pcase (plist-get spec :mark)
      ("clip" (or (ignore-errors (current-kill 0 t)) (user-error "The kill ring is empty")))
      ("primary" (or (ignore-errors (gui-get-primary-selection)) (user-error "No primary selection")))
      (_ (plist-get spec :literal)))))

(defun voxmacs--run-action (text action spec)
  "Resolve the targets in SPEC, a parsed action plist, and run ACTION."
  (condition-case err
      (voxmacs--run-action-1 text action spec)
    (user-error (voxmacs--report text 'failed "%s" (error-message-string err)))))

(defun voxmacs--run-action-1 (text action spec)
  (let ((dest-spec (plist-get spec :destination)))
    (cond
     ((member action '("copy" "carve"))
      (voxmacs--run-action-1 text (if (equal action "copy") "bring" "move")
                             (append spec '(:position "to" :destination (:modifiers nil :mark "clip")))))
     ((equal action "paste")
      (voxmacs--run-action-1 text "bring" (list :modifiers nil :mark "clip"
                                                :position (plist-get spec :position)
                                                :destination (cl-loop for (k v) on spec by #'cddr
                                                                       unless (eq k :position) append (list k v)))))
     ((and (member action '("bring" "move")) (voxmacs--text-of spec))
      (let ((dest (if dest-spec (voxmacs--pieces dest-spec) (voxmacs--here))))
        (if (stringp dest) (voxmacs--report text 'failed "%s" dest)
          (voxmacs--act text 'put (list (voxmacs--text-of spec) (plist-get spec :position) dest)))))
     ((member (plist-get dest-spec :mark) '("clip" "primary"))
      (let ((targets (voxmacs--pieces spec)))
        (if (stringp targets) (voxmacs--report text 'failed "%s" targets)
          (if (equal (plist-get dest-spec :mark) "clip")
              (kill-new (voxmacs--joined targets))
            (gui-set-selection 'PRIMARY (voxmacs--joined targets)))
          (if (equal action "move")
              (voxmacs--run-action-1 text "chuck" (cl-loop for (k v) on spec by #'cddr
                                                           unless (memq k '(:destination :position))
                                                           append (list k v)))
            (voxmacs--report text 'executed)))))
     ((seq-some (lambda (m) (member m '("clip" "primary")))
                (list (plist-get spec :mark) (plist-get dest-spec :mark)))
      (voxmacs--report text 'failed "the kill ring and primary selection are not in a buffer"))
     (t (voxmacs--run-targets text action spec)))))

(defun voxmacs--run-targets (text action spec)
  (let* ((spec (voxmacs--infer-its spec))
         (targets (voxmacs--pieces spec))
         (dest-spec (plist-get spec :destination))
         (dest (and dest-spec (voxmacs--pieces dest-spec))))
    (cond
     ((stringp targets) (voxmacs--report text 'failed "%s" targets))
     ((stringp dest) (voxmacs--report text 'failed "%s" dest))
     ((and (null targets) (equal action "take"))
      (deactivate-mark)
      (voxmacs--report text 'executed))
     ((or (null targets) (and dest-spec (null dest)))
      (voxmacs--report text 'failed "nothing to %s" action))
     ((equal action "place")
      (setq voxmacs-scopes-instance-reference (mapcar #'voxmacs--region targets))
      (voxmacs--report text 'executed))
     ((and (member action voxmacs--needs-content)
           (seq-some (lambda (tg) (and (not (voxmacs-scopes-prop tg :position))
                                       (not (member (voxmacs-scopes-prop tg :scope) '("line" "full line")))
                                       (let ((r (voxmacs--region tg))) (= (car r) (cdr r)))))
                     targets))
      (voxmacs--report text 'failed "nothing to %s here" action))
     ((and (member action voxmacs--cursor-actions)
           (cdr (delete-dups (mapcar #'cursorfree-buffer targets))))
      (voxmacs--report text 'failed "cursors can't span buffers"))
     ((and (equal action "comment")
           (seq-some (lambda (tg) (not (buffer-local-value 'comment-start (cursorfree-buffer tg)))) targets))
      (voxmacs--report text 'failed "no comment syntax here"))
     ((equal action "chuck")
      (let* ((just (seq-filter #'voxmacs--exact-removal-p targets))
             (regions (voxmacs--merge
                       (mapcar (lambda (tg) (voxmacs-scopes-removal (voxmacs-scopes-prop tg :scope) (voxmacs--region tg)))
                               (seq-remove #'voxmacs--exact-removal-p targets))))
             (exact (mapcar (lambda (tg) (voxmacs-scopes-removal (voxmacs-scopes-prop tg :scope) (voxmacs--region tg)))
                            just)))
        (voxmacs--act text 'chuck
                      (list (append (mapcar #'cursorfree-make-target regions)
                                    (mapcar (lambda (r) (cursorfree-make-target r :deletion-region r)) exact)))
                      (append regions exact))))
     (t (voxmacs--act text (intern action)
                      (if dest (list targets (plist-get spec :position) dest) (list targets))
                      (when (member action '("change" "move"))
                        (mapcar #'voxmacs--region targets)))))))

(defun voxmacs--exact-removal-p (target)
  "Whether deleting TARGET removes only its text: with \"just\", for a
blank line, or for delimiters stuck to the text before them, as in
\"call(x)\"."
  (or (voxmacs-scopes-prop target :just)
      (and (member (voxmacs-scopes-prop target :scope) '("line" "full line"))
           (with-current-buffer (cursorfree-buffer target)
             (let ((r (voxmacs-scopes-region target)))
               (string-blank-p (buffer-substring (car r) (cdr r))))))
      (and (let ((scope (voxmacs-scopes-prop target :scope)))
             (or (voxmacs-scopes-delimited-p scope) (equal scope "call")))
           (with-current-buffer (cursorfree-buffer target)
             (let ((c (char-before (car (voxmacs-scopes-region target)))))
               (and c (not (memq c '(?\s ?\t ?\n)))))))))

(defun voxmacs--merge (regions)
  "REGIONS, marker pairs, in order per buffer, joining those that overlap
or have only whitespace between them, so that they are removed as one."
  (mapcan (lambda (buffer)
            (with-current-buffer buffer
              (voxmacs--merge-1 (seq-filter (lambda (r) (eq (marker-buffer (car r)) buffer)) regions))))
          (delete-dups (mapcar (lambda (r) (marker-buffer (car r))) regions))))

(defun voxmacs--merge-1 (regions)
  (let (out)
    (dolist (r (sort (copy-sequence regions) #'car-less-than-car) (nreverse out))
      (if (and out (or (<= (car r) (cdar out))
                       (string-blank-p (buffer-substring (cdar out) (car r)))))
          (setcdr (car out) (max (cdr r) (cdar out)))
        (push (cons (car r) (cdr r)) out)))))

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
                              (cl-loop for (k v) on p by #'cddr
                                       unless (memq k '(:modifiers :color :shape :letter :mark :number :literal :window))
                                       append (list k v))))))
                (span (p)
                  (let ((start (primitive p)))
                    (if-let* ((end (plist-get p :end)))
                        (plist-put (copy-sequence start) :end (primitive end))
                      start)))
                (target (p)
                  (if-let* ((items (plist-get p :items)))
                      (list :items (mapcar #'span items))
                    (span p))))
      (let ((main (target (cl-loop for (k v) on spec by #'cddr
                                   unless (memq k '(:destination :position)) append (list k v)))))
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
  "Cursorfree targets for the regions SPEC names, or a string saying why
there are none."
  (condition-case err
      (mapcan #'voxmacs--span (or (plist-get spec :items) (list spec)))
    (user-error (error-message-string err))))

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

(defvar voxmacs--that nil
  "Marker pairs (BEG . END) around what the last voice command acted on.")

(defvar voxmacs--source nil
  "Marker pairs (BEG . END) around the sources of the last bring, move,
swap or clone.")

(defun voxmacs--reformat (text how)
  "Capitalize the last phrase, take its capital away, or join it to the
text before it, as HOW says."
  (let ((that (car voxmacs--that)))
    (if (not (and that (marker-buffer (car that))))
        (voxmacs--report text 'failed "nothing to call that yet")
      (with-current-buffer (marker-buffer (car that))
        (voxmacs--act text 'reformat (cons how that))))))

(defun voxmacs--mark-regions (mark &optional bare)
  "Marker pairs (BEG . END) for the regions MARK names.
With BARE, \"this\" without a selection is the cursor itself, for a
modifier to widen, rather than the symbol there."
  (pcase mark
    (`(:color ,color :letter ,letter . ,shape)
     (list (or (voxmacs-hats-resolve color (voxmacs-grammar-letter-char letter) (plist-get shape :shape))
               (user-error "no %s hat on %s" (string-join (delq nil (list color (plist-get shape :shape))) " ") letter))))
    ('(:mark "this")
     (mapcar (lambda (r) (cons (copy-marker (car r)) (copy-marker (cdr r)))) (voxmacs--this-regions bare)))
    ('(:mark "that") (voxmacs--live voxmacs--that "that"))
    ('(:mark "source") (voxmacs--live voxmacs--source "source"))
    ('(:mark "nothing") nil)
    (`(:literal ,literal) (list (voxmacs--nearest literal)))))

(defun voxmacs--live (regions name)
  "Copies of REGIONS whose buffers are live, or an error naming NAME."
  (or (mapcan (lambda (m) (when (marker-buffer (car m)) (list (cons (copy-marker (car m)) (copy-marker (cdr m))))))
              regions)
      (user-error "nothing to call %s yet" name)))

(defun voxmacs--nearest (string)
  "Markers around the occurrence of STRING nearest point."
  (save-excursion
    (let* ((pt (point))
           (after (and (search-forward string nil t) (match-beginning 0)))
           (before (progn (goto-char (min (point-max) (+ pt (length string))))
                          (and (search-backward string nil t) (point))))
           (at (cond ((not (and after before)) (or after before))
                     ((<= (- after pt) (- pt before)) after)
                     (t before))))
      (unless at (user-error "no %S here" string))
      (cons (copy-marker at) (copy-marker (+ at (length string)))))))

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
                  (mapcar (lambda (c)
                            (funcall at (marker-position (overlay-get c 'point))
                                     (marker-position (overlay-get c 'mark))
                                     (overlay-get c 'mark-active)))
                          (mc/all-fake-cursors))))
          #'car-less-than-car)))

(defun voxmacs--region (target)
  (let ((r (cursorfree-region-content-region target)))
    (cons (copy-marker (car r)) (copy-marker (cdr r)))))

(defun voxmacs--act (text action args &optional flash)
  "Run ACTION on ARGS as one voice command, after highlighting FLASH.
FLASH is a list of marker pairs (BEG . END) about to be removed."
  (if (and flash (> voxmacs-flash-duration 0))
      (let ((buffer (current-buffer))
            (overlays (mapcar (lambda (r)
                                (let ((ov (make-overlay (car r) (cdr r) (marker-buffer (car r)))))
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
  "Run ACTION on ARGS as one undo step in each buffer it touches, and
remember it for voice undo."
  (let ((buffers (delete-dups
                  (cons (current-buffer)
                        (pcase action
                          ((or 'insert 'type 'pair 'prose 'erase 'reformat) nil)
                          ('put (mapcar #'cursorfree-buffer (nth 2 args)))
                          (_ (mapcar #'cursorfree-buffer (append (car args) (nth 2 args)))))))))
    (if-let* ((off (seq-find (lambda (b) (eq (buffer-local-value 'buffer-undo-list b) t)) buffers)))
        (voxmacs--report text 'failed "undo is disabled in %s" (buffer-name off))
      (let* ((window (selected-window))
             (states (mapcar #'voxmacs--cursor-state buffers))
             (group (mapcan (lambda (b) (with-current-buffer b (undo-boundary) (prepare-change-group)))
                            buffers))
             (heads (mapcar (lambda (b) (buffer-local-value 'buffer-undo-list b)) buffers))
             (ok nil))
        (unwind-protect
            (progn
              (activate-change-group group)
              (voxmacs--do action args)
              (setq ok t))
          (if ok (accept-change-group group) (cancel-change-group group)))
        (undo-amalgamate-change-group group)
        (push (cons window
                    (cl-mapcar (lambda (buffer head state)
                                 (with-current-buffer buffer
                                   (prog1 (cons buffer (cons (cl-loop for tail on buffer-undo-list
                                                                      until (eq tail head)
                                                                      when (car tail) collect (car tail))
                                                             state))
                                     (undo-boundary)
                                     (setq voxmacs--tick (buffer-chars-modified-tick)))))
                               buffers heads states))
              voxmacs--history)
        (setq voxmacs--redo nil)
        (when (nthcdr voxmacs--history-length voxmacs--history)
          (setcdr (nthcdr (1- voxmacs--history-length) voxmacs--history) nil))
        (voxmacs--report text 'executed)))))

(defun voxmacs--cursor-state (buffer)
  "(POINT MARK MARK-ACTIVE WINDOW) of BUFFER, POINT as its window shows it."
  (with-current-buffer buffer
    (let ((window (get-buffer-window buffer)))
      (list (if window (window-point window) (point)) (copy-marker (mark t)) mark-active window))))

(defun voxmacs--markers (region)
  "Markers around REGION that grow with text inserted at its end."
  (cons (copy-marker (car region)) (copy-marker (cdr region) t)))

(defun voxmacs--do (action args)
  "Run ACTION on ARGS and remember what \"that\" names afterwards.
For `insert', ARGS is (FORMATTER . WORDS); for `type', a string; for
`prose', (WORDS . RAW); for `erase', (BEG . END); for `reformat', (HOW
BEG . END), BEG and END markers around the last phrase; for
`pair', a paired delimiter scope, typed with point inside;
otherwise it is (SOURCES) or
\(SOURCES POSITION DESTINATIONS), lists of cursorfree targets."
  (setq voxmacs--that
        (pcase action
          ('insert (list (voxmacs-dictate-insert (car args) (cdr args))))
          ('type (list (voxmacs--type args)))
          ('prose (let ((r (voxmacs-dictate-prose (car args) (cdr args))))
                    (push (buffer-substring-no-properties (car r) (cdr r)) voxmacs--recent)
                    (when (nthcdr voxmacs--history-length voxmacs--recent)
                      (setcdr (nthcdr (1- voxmacs--history-length) voxmacs--recent) nil))
                    (list r)))
          ('erase (delete-region (car args) (cdr args))
                  (list (cons (point-marker) (point-marker))))
          ('reformat
           (pcase-let ((`(,how ,beg . ,end) args))
             (pcase how
               ("no space" (delete-region (save-excursion (goto-char beg) (skip-chars-backward " \t") (point)) beg))
               (_ (save-excursion
                    (goto-char beg)
                    (let ((c (char-after)))
                      (when (and c (< (point) end))
                        (delete-char 1)
                        (insert (if (equal how "cap") (upcase c) (downcase c))))))))
             (list (cons beg end))))
          ('put (apply #'voxmacs--put args))
          ('pair (let ((d (voxmacs-scopes-delimiters args)))
                   (prog1 (list (voxmacs--type (concat (car d) (cdr d))))
                     (backward-char (length (cdr d))))))
          (_ (apply #'voxmacs--act-on action args)))))

(defun voxmacs--type (string)
  "Insert STRING at point, replacing an active region.  Return markers
around it."
  (when (use-region-p)
    (delete-region (region-beginning) (region-end))
    (deactivate-mark))
  (let ((beg (point-marker)))
    (insert string)
    (cons beg (point-marker))))

(defun voxmacs--parallel (targets)
  "One cursorfree target for TARGETS, parallel when there are several."
  (if (cdr targets) (make-cursorfree--parallel :targets targets) (car targets)))

(defun voxmacs--act-on (action sources &optional position dests)
  "Run ACTION on SOURCES, or bring them to DESTS.
Return markers around each region \"that\" names afterwards."
  (let ((target (voxmacs--parallel sources))
        (that (mapcar (lambda (s) (voxmacs--markers (voxmacs--region s))) sources)))
    (when (member (symbol-name action) voxmacs--cursor-actions)
      (when (bound-and-true-p multiple-cursors-mode) (multiple-cursors-mode 0))
      (voxmacs--focus (cursorfree-buffer (car sources)))
      (when (bound-and-true-p multiple-cursors-mode) (multiple-cursors-mode 0)))
    (when (memq action '(bring move swap clone))
      (setq voxmacs--source (mapcar (lambda (s) (voxmacs--markers (voxmacs--region s))) sources)))
    (pcase action
      ('take
       (if (seq-every-p (lambda (s) (voxmacs-scopes-prop s :position)) sources)
           (progn (deactivate-mark)
                  (cursorfree-on-content-region-cursor-effect target (lambda (r) (goto-char (car r)))))
         (cursorfree-select target)
         (activate-mark)
         (setq deactivate-mark nil)))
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
      ('comment (voxmacs--on-lines sources #'comment-or-uncomment-region))
      ((or 'indent 'dedent)
       (voxmacs--on-lines sources (lambda (beg end)
                                    (indent-rigidly beg end (if (eq action 'indent) standard-indent
                                                              (- standard-indent))))))
      ('join (voxmacs--each sources (lambda (r)
                                      (if (voxmacs--one-line-p r)
                                          (save-excursion (goto-char (car r)) (join-line t))
                                        (join-line nil (car r) (cdr r))))))
      ('break (voxmacs--each sources (lambda (r)
                                       (save-excursion (goto-char (car r)) (delete-horizontal-space t))))
              (cursorfree-break target))
      ('drop (mapc #'cursorfree-drop sources))
      ('float (mapc #'cursorfree-float sources))
      ('puff (mapc #'cursorfree-puff sources))
      ('clone\ up
       (setq that (mapcan (lambda (s) (voxmacs--put (cursorfree-get s) "before" (list s))) sources)))
      ('give (voxmacs--give sources))
      ((or 'drag\ up 'drag\ down)
       (setq that (voxmacs--each sources (lambda (r) (voxmacs--drag r (eq action 'drag\ up))))))
      ((or 'drink 'pour)
       (deactivate-mark)
       (cursorfree-on-content-region-cursor-effect target
         (lambda (r)
           (funcall (if (eq action 'drink) #'cursorfree-drink #'cursorfree-pour)
                    (cursorfree-make-target r))
           (when (derived-mode-p 'prog-mode) (indent-according-to-mode))))
       (setq that (list (voxmacs--markers (cons (point) (point)))))))
    that))

(defun voxmacs--each (sources f)
  "Call F with the region of each of SOURCES, last first, in its buffer.
Return what F returns, in order."
  (nreverse (mapcar (lambda (s)
                      (with-current-buffer (cursorfree-buffer s)
                        (funcall f (voxmacs--region s))))
                    (reverse sources))))

(defun voxmacs--line-span (r)
  "Markers at the start of the first line and the end of the last line
REGION R touches.  A region ending at a line start ends on the line
before."
  (save-excursion
    (let ((beg (progn (goto-char (car r)) (line-beginning-position))))
      (goto-char (cdr r))
      (when (and (bolp) (> (point) beg)) (backward-char))
      (cons (copy-marker beg) (copy-marker (line-end-position) t)))))

(defun voxmacs--one-line-p (r)
  (let ((lines (voxmacs--line-span r)))
    (not (string-search "\n" (buffer-substring (car lines) (cdr lines))))))

(defun voxmacs--on-lines (sources f)
  "Call F with the start and end of the lines each of SOURCES touches."
  (voxmacs--each sources (lambda (r) (let ((lines (voxmacs--line-span r))) (funcall f (car lines) (cdr lines))))))

(defun voxmacs--give (sources)
  "Drop the selection and the cursors inside SOURCES."
  (voxmacs--each sources
                 (lambda (r)
                   (when (and (region-active-p) (< (region-beginning) (cdr r)) (> (region-end) (car r)))
                     (deactivate-mark))
                   (when (bound-and-true-p multiple-cursors-mode)
                     (dolist (c (mc/all-fake-cursors))
                       (when (<= (car r) (overlay-get c 'point) (cdr r))
                         (mc/remove-fake-cursor c)))
                     (when (= (mc/num-cursors) 1) (multiple-cursors-mode 0))))))

(defun voxmacs--drag (r up)
  "Move the lines region R touches one line UP or down, by moving the
line next to them, so markers in them stay.  Point moves with them if
it is on them.  Return markers around them."
  (let* ((lines (voxmacs--line-span r))
         (beg (marker-position (car lines)))
         (end (marker-position (cdr lines)))
         (pt (point))
         (start
          (if up
              (let ((above (save-excursion (goto-char beg) (forward-line -1) (point))))
                (when (= above beg) (user-error "Nothing above to drag past"))
                (let ((line (buffer-substring above (1- beg))))
                  (delete-region above beg)
                  (goto-char (- end (- beg above)))
                  (insert "\n" line)
                  above))
            (when (= end (point-max)) (user-error "Nothing below to drag past"))
            (let ((line (buffer-substring (1+ end) (save-excursion (goto-char (1+ end)) (line-end-position)))))
              (delete-region end (+ end 1 (length line)))
              (goto-char beg)
              (insert-before-markers line "\n")
              (+ beg (length line) 1)))))
    (goto-char (if (<= beg pt end) (+ start (- pt beg)) pt))
    (cons (copy-marker start) (copy-marker (+ start (- end beg)) t))))

(defun voxmacs--focus (buffer)
  "Select a window showing BUFFER and make it current."
  (unless (eq buffer (window-buffer))
    (if-let* ((window (get-buffer-window buffer)))
        (select-window window)
      (switch-to-buffer buffer)))
  (set-buffer buffer))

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
       (with-current-buffer (marker-buffer at)
         (if (equal position "after")
             (cons (copy-marker (- end (length content))) end)
           (cons at (copy-marker (+ at (length content)) t))))))
   dests))

(defun voxmacs--replay (text from to verb)
  "Undo the newest command on the stack FROM, in every buffer it changed,
and push what undoes that onto the stack TO.  VERB names it in messages."
  (let* ((changes (cdr (car (symbol-value from))))
         (edited (seq-filter (lambda (c) (nth 1 c)) changes)))
    (cond
     ((null (symbol-value from))
      (voxmacs--report text 'failed "nothing to %s" verb))
     ((seq-some (lambda (c) (not (buffer-live-p (car c)))) edited)
      (set from (cdr (symbol-value from)))
      (voxmacs--report text 'failed "a buffer the last voice command changed was killed"))
     ((seq-some (lambda (c) (with-current-buffer (car c)
                              (/= voxmacs--tick (buffer-chars-modified-tick))))
                edited)
      (voxmacs--report text 'failed "buffer was edited since the last voice command"))
     (t
      (let ((window (car (car (symbol-value from))))
            (selected (selected-window))
            inverse)
        (set from (cdr (symbol-value from)))
        (pcase-dolist (`(,buffer ,entries ,pt ,mk ,active ,buffer-window) changes)
          (when (buffer-live-p buffer)
            (with-current-buffer buffer
              (let ((state (voxmacs--cursor-state buffer))
                    (head buffer-undo-list))
                (voxmacs--restore entries pt mk active)
                (push (cons buffer (cons (cl-loop for tail on buffer-undo-list
                                                  until (eq tail head)
                                                  when (car tail) collect (car tail))
                                         state))
                      inverse))
              (when (and (window-live-p buffer-window) (eq (window-buffer buffer-window) buffer))
                (set-window-point buffer-window pt)))))
        (set to (cons (cons selected (nreverse inverse)) (symbol-value to)))
        (when (window-live-p window) (select-window window))
        (setq deactivate-mark nil)
        (voxmacs--report text 'executed))))))

(defun voxmacs--restore (entries pt mk active)
  "Undo ENTRIES in this buffer and put point and mark back."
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
  (setq voxmacs--tick (buffer-chars-modified-tick)))

(provide 'voxmacs-actions)
;;; voxmacs-actions.el ends here
