;;; voxmacs-actions.el --- Command executor for voxmacs -*- lexical-binding: t -*-

;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:

;; Runs parsed commands from the selected window's buffer.  Actions
;; (`voxmacs-define-action') act on targets; other commands
;; (`voxmacs-define-command') take the fields the grammar fills.  Each
;; has a handler, which signals a `user-error' to refuse, and a command
;; named after its words, `voxmacs-say-chuck' or
;; `voxmacs-say-scratch-that', which a voice command counts as and M-x
;; runs on the selection.
;; Targets may be in any visible window: edits happen there without
;; moving focus, while actions that place the cursor select the
;; target's window.

;;; Code:

(require 'cl-lib)
(require 'pulse)
(require 'cursorfree-core)
(require 'multiple-cursors)
(require 'voxmacs-grammar)
(require 'voxmacs-parse)
(require 'voxmacs-loop)
(require 'voxmacs-commands)
(require 'voxmacs-dictate)
(require 'voxmacs-code)
(require 'voxmacs-code-languages)
(require 'voxmacs-scopes)
(require 'voxmacs-languages)
(require 'voxmacs-targets)
(require 'voxmacs-history)

(defcustom voxmacs-flash-duration 0.15
  "Seconds to highlight a target before a destructive action; 0 disables."
  :type 'number
  :group 'voxmacs)

(defface voxmacs-flash '((t :inherit pulse-highlight-start-face)) "Target flash.")

(defcustom voxmacs-changed-duration 0.6
  "Seconds to highlight what a voice command changed; 0 disables.  Text
typed at the cursor is not highlighted."
  :type 'number
  :group 'voxmacs)

(defface voxmacs-changed '((t :inherit highlight)) "What a voice command changed.")

(defvar-local voxmacs-vocabulary nil
  "Vocabulary used while awake in this buffer, a key of `templates' in the
vocabulary file.  The `code' vocabulary adds scopes such as funk and arg.
nil picks `code' in programming modes, wherever a tree-sitter parser is
active, under a forced language and in Org and Markdown buffers with code
blocks, and `awake' elsewhere.")

(defun voxmacs--code-vocabulary (mixed)
  "The vocabulary the command set has a code buffer heard with, while
MIXED or awake, or nil when it names none."
  (funcall (if mixed #'cdr #'car) (voxmacs-phony-data :code)))

(defun voxmacs-buffer-vocabulary ()
  (or voxmacs-vocabulary
      (and (or (derived-mode-p 'prog-mode) (voxmacs-scopes--treesit-p) (voxmacs-languages-code-p))
           (voxmacs--code-vocabulary nil))
      'awake))

(defun voxmacs-awake-vocabulary ()
  "The vocabulary while awake: that of the selected window's buffer, or
the code vocabulary when another visible window shows code, since hats
there can be targets.  A prompt keeps the vocabulary of the window it
was opened from."
  (with-current-buffer (window-buffer (or (minibuffer-selected-window) (selected-window)))
    (let ((own (voxmacs-buffer-vocabulary))
          (code (voxmacs--code-vocabulary nil)))
      (if (and code (eq own 'awake) (not voxmacs-vocabulary)
               (seq-some (lambda (w) (with-current-buffer (window-buffer w) (eq (voxmacs-buffer-vocabulary) code)))
                         (window-list-1 nil 'nomini 'visible)))
          code
        own))))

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
         (or (and (eq (voxmacs-awake-vocabulary) (voxmacs--code-vocabulary nil)) (voxmacs--code-vocabulary t))
             'mixed))
        (t (voxmacs-awake-vocabulary))))

(defvar voxmacs-command-functions nil
  "Functions called with (TEXT RESULT) after each command is handled.
RESULT is `executed', `ignored', `rejected' or `failed'.")

(defvar voxmacs--queue nil)

(defvar voxmacs-running-function nil
  "The command of the voice command being reported, such as
`voxmacs-say-chuck', or nil when it is not a command.")

(defun voxmacs-set-state (state)
  (unless (eq state voxmacs-state)
    (setq voxmacs-state state)
    (run-hook-with-args 'voxmacs-state-change-functions state)
    (force-mode-line-update t)))

(defvar voxmacs--speech-modes-used nil
  "Whether a speech mode other than `command' was used, so the helper
builds them ahead.")

(defun voxmacs-set-speech-mode (mode)
  "Take awake speech as MODE says: `command', `dictation' or `mixed'."
  (unless (or (eq mode 'command) voxmacs-dictation-available)
    (user-error "%s mode needs the dictation model; see the README" mode))
  (unless (eq mode 'command)
    (setq voxmacs--speech-modes-used t))
  (unless (eq mode voxmacs-speech-mode)
    (setq voxmacs-speech-mode mode voxmacs-dictate-next nil)
    (run-hook-with-args 'voxmacs-state-change-functions voxmacs-state)
    (force-mode-line-update t)))

(declare-function transient-active-prefix "transient")

(defun voxmacs--idle-p ()
  "Whether a `voxmacs-say' event would run as a command next: Emacs
waits for a command, not halfway through a key sequence or in a
transient menu, which refuses events it does not bind, under no map that
takes the event; or a voice command runs."
  (or voxmacs-loop--queued
      (and (null this-command)
           (zerop (length (this-command-keys-vector)))
           (not (and (fboundp 'transient-active-prefix) (transient-active-prefix)))
           (eq (key-binding [voxmacs-say] t) #'voxmacs-voice-command))))

(defvar voxmacs--answer-function nil
  "Function called with (ANSWER RESULT MESSAGE) for each command of a
phrase the helper waits to have answered, as `voxmacs--report' reports.")

(defvar voxmacs--answer nil
  "The answer the helper waits for of the phrase running, or nil.")

(defun voxmacs--answer-later ()
  "Have the phrase running wait to be answered until the call
`voxmacs-loop-call' queues has run, refused if it signals."
  (when-let* ((answer voxmacs--answer))
    (when (car answer) (cl-incf (cadr answer)))
    (lambda (err)
      (when voxmacs--answer-function
        (funcall voxmacs--answer-function answer (if err 'failed 'executed)
                 (and err (error-message-string err)))))))

(setq voxmacs-loop-call-function #'voxmacs--answer-later)

(defun voxmacs-execute (text &optional said answer hats)
  "Run command TEXT in the selected window's buffer.  SAID is its
commands as the helper parsed them; without it, TEXT is parsed now.
ANSWER is passed to `voxmacs--answer-function' with each command's
report.  HATS, as `voxmacs-hats-snapshot' gives them, are where hats
were when an earlier part of the utterance ran.
When Emacs is idle, TEXT runs as a command, `voxmacs-voice-command', so
command hooks and keyboard macros see it.  Otherwise it runs now, so it
can answer a running command's prompt."
  (voxmacs-loop--events)
  (cond ((voxmacs--idle-p) (voxmacs--say-later text said answer hats))
        ((and defining-kbd-macro (not executing-kbd-macro) (minibufferp (window-buffer (selected-window)))
              (voxmacs--parse-chain text said))
         ;; Recorded as said, so playing the macro says it in the prompt;
         ;; the keys it presses stay out.
         (store-kbd-macro-event (list 'voxmacs-say text))
         (let ((voxmacs-loop--queued 0)) (voxmacs--execute-now text said answer hats)))
        (t (voxmacs--execute-now text said answer hats))))

(defun voxmacs--said-plist (said answer hats)
  `(:said ,said ,@(when answer (list :answer answer)) ,@(when hats (list :run-hats hats))))

(defun voxmacs--event (text said &optional answer hats)
  "The event that runs TEXT, whose commands the helper parsed as SAID."
  (if (or said answer)
      (list 'voxmacs-say text (voxmacs--said-plist said answer hats))
    (list 'voxmacs-say text)))

(defun voxmacs--say-later (text &optional said answer hats)
  "Queue TEXT, parsed as SAID, for the command loop.  Text that is not a
command is reported now instead, leaving `last-command' and any keyboard
macro alone."
  (voxmacs-loop--events)
  (if (voxmacs--parse-chain text said)
      (setq unread-command-events (append unread-command-events (list (voxmacs--event text said answer hats))))
    (voxmacs--execute-now text said answer hats)))

(defun voxmacs--execute-now (text &optional said answer hats)
  (setq voxmacs--queue (append voxmacs--queue (list (if (or said answer)
                                                         (cons text (voxmacs--said-plist said answer hats))
                                                       text))))
  (while voxmacs--queue
    (let ((next (pop voxmacs--queue)))
      (if (consp next) (voxmacs--run (car next) (cdr next)) (voxmacs--run next)))))

(defun voxmacs--run-next (texts)
  "Run the commands TEXTS before any other waiting voice command."
  (if voxmacs-loop--queued
      (apply #'voxmacs-loop-next (mapcar (lambda (text) (list 'voxmacs-say text)) texts))
    (setq voxmacs--queue (append texts voxmacs--queue))))

(defvar voxmacs--spoken nil
  "(COMMAND . TEXT): the last voice command \"again\" and `repeat' would
say again, as its `voxmacs-say-' command and its words.")

(defun voxmacs-voice-command (event)
  "Run the voice command EVENT carries.  It counts as its `voxmacs-say-'
command, so `last-command' and `repeat' see that."
  (interactive "e")
  (when (and defining-kbd-macro (not executing-kbd-macro) (plist-get (nth 2 event) :said))
    ;; A macro says its words again where it is played.
    (cancel-kbd-macro-events)
    (store-kbd-macro-event (list 'voxmacs-say (cadr event))))
  (let* ((text (cadr event))
         (fn (let ((voxmacs-loop--queued 0)) (voxmacs--run text (nth 2 event)))))
    (when (and fn (eq this-command 'voxmacs-voice-command))
      (setq this-command fn real-this-command fn))))

(defun voxmacs--report (text result &optional fmt &rest args)
  (let ((said (when fmt (apply #'format fmt args))))
    (when fmt (message "voxmacs: %s%s" said (if (eq result 'failed) (or voxmacs--chain-note "") "")))
    (when (and voxmacs--answer voxmacs--answer-function)
      (funcall voxmacs--answer-function voxmacs--answer result said)))
  (run-hook-with-args 'voxmacs-command-functions text result))

;;;; Registries

(defvar voxmacs--actions nil
  "Alist of (NAME . PROPERTIES), the actions `voxmacs-define-action' made.")

(defvar voxmacs--commands nil
  "Alist of (NAME . PROPERTIES), the commands `voxmacs-define-command' made.")

(eval-and-compile
  (defun voxmacs--say-symbol (name)
    (intern (concat "voxmacs-say-" (string-replace " " "-" name))))

  (defun voxmacs--handler-symbol (name)
    (intern (concat "voxmacs--say-" (string-replace " " "-" name))))

  (defun voxmacs--lax-arglist (arglist)
    "ARGLIST taking, and ignoring, any keywords it does not name."
    (cond ((memq '&allow-other-keys arglist) arglist)
          ((memq '&key arglist) (append arglist '(&allow-other-keys)))
          (t (append arglist '(&key &allow-other-keys)))))

  (defun voxmacs--definition (registry name arglist docstring body)
    "Code defining NAME's handler, the command `voxmacs-say-NAME', and
registering them in REGISTRY with the properties BODY starts with."
    (let ((handler (voxmacs--handler-symbol name))
          (words (and (eq registry 'voxmacs--commands)
                      (seq-some (lambda (a) (and (symbolp a) (not (memq a '(&key count))))) arglist)))
          props)
      (while (keywordp (car body))
        (push (pop body) props)
        (push (pop body) props))
      `(progn
         (cl-defun ,handler ,(voxmacs--lax-arglist arglist) ,docstring ,@body)
         (voxmacs--register ',registry ,name
                            (list :function #',handler
                                  :command (voxmacs--define-say ',registry ,name ,docstring ,(and words t))
                                  ,@(nreverse props)))
         (put ',(voxmacs--say-symbol name) 'find-function-type-alist '((nil . voxmacs--find-definition)))))))

(defun voxmacs--define-say (registry name doc &optional needs-words)
  "Define the command `voxmacs-say-NAME', documented by DOC, which runs
NAME from REGISTRY as `voxmacs--say-interactively' says.  With
NEEDS-WORDS it refuses, since only speech fills its arguments.  Return
the command."
  (let ((fn (voxmacs--say-symbol name)))
    (defalias fn (lambda (&optional arg)
                   (interactive "P")
                   (voxmacs--say-interactively registry name arg needs-words))
      doc)
    (put fn 'voxmacs-name name)
    (put fn 'function-documentation `(voxmacs--say-doc ,doc ,name))
    (voxmacs-compat-run-once (list fn) voxmacs-loop--events-mode)
    fn))

(defun voxmacs--say-doc (doc name)
  "DOC, then how to say NAME, as `voxmacs-spoken-forms' has it now."
  (concat doc "\n\nSay: " (string-join (or (voxmacs-grammar-sayings name) (list name)) "\n     ")))

(defun voxmacs--say-interactively (registry name arg needs-words)
  "Run NAME from REGISTRY as a command: under `repeat', the words last
spoken for it again; otherwise an action on the selection or the cursor,
or a command with ARG as its count, refusing with NEEDS-WORDS."
  (let ((fn (voxmacs--say-symbol name))
        (voxmacs-loop--queued 0))
    (cond ((and (eq real-this-command 'repeat) (eq (car voxmacs--spoken) fn))
           (voxmacs--run (cdr voxmacs--spoken)))
          (needs-words (user-error "`%s' takes words; say it instead" fn))
          (t (with-current-buffer (window-buffer (selected-window))
               (voxmacs--run-parsed
                name (if (eq registry 'voxmacs--actions)
                         (list :action name :modifiers nil :mark "this")
                       (append (list :command name) (and arg (list :count (prefix-numeric-value arg)))))
                (cdr (assoc name (symbol-value registry)))))))))

(defun voxmacs--find-definition (fn)
  "Move to the `voxmacs-define-action' or `voxmacs-define-command' that
made FN in this buffer, for `find-function'."
  (re-search-forward (format "^(voxmacs-define-\\(?:action\\|command\\) %S" (get fn 'voxmacs-name)) nil t))

(defun voxmacs--register (registry name props)
  (when (assoc name (symbol-value (if (eq registry 'voxmacs--actions) 'voxmacs--commands 'voxmacs--actions)))
    (error "voxmacs: %S is both an action and a command" name))
  (setf (alist-get name (symbol-value registry) nil nil #'equal) props))

(defmacro voxmacs-define-action (name arglist docstring &rest body)
  "Define the action NAME, a word the vocabulary's action slots bind, and
the command `voxmacs-say-NAME', which acts on the selection or the
cursor.  BODY takes the targets, as cursorfree
targets, then the keywords ARGLIST names from :position, :dests (the
destinations), :name, :snippet, :formatter and :here.  Afterwards \"that\" names
the targets, or what the body passed to `voxmacs-that'.
BODY may start with:
  :cursor t          leave cursors on the targets, in their window
  :needs-content t   refuse an empty target
  :flash t           highlight the targets first
  :source t          remember the targets for the \"source\" mark
  :here t            pass the cursors before the action as :here
  :check FN          FN of the targets gives a reason to refuse, or nil
  :prepare FN        FN of the targets gives (TARGETS . FLASH) to act on
  :spec FN           FN rewrites the parsed target before resolving it
  :redirect FN       FN of the parsed command gives (ACTION . COMMAND)
                     to run instead
  :default-dests FN  FN gives the destinations when none was said
  :on-nothing FN     run FN when there are no targets, instead of failing
  :direct t          run outside the undo history, changing no text
  :accepts-text t    a store or literal target is put at the destinations
  :after-store NAME  with a store destination, run action NAME on the
                     targets after storing them
  :cursorless (LABEL THEIRS OURS)  how it differs from Cursorless or
                     Talon, a row of the documentation's table under
                     LABEL, or NAME when LABEL is nil"
  (declare (indent 2) (doc-string 3))
  (voxmacs--definition 'voxmacs--actions name arglist docstring body))

(defmacro voxmacs-define-command (name arglist docstring &rest body)
  "Define the command NAME, the words the vocabulary names it by, and the
command `voxmacs-say-NAME', whose prefix argument is the count.  BODY
takes the keywords ARGLIST names from
the fields the grammar fills (:name, :formatter, :text, :language,
:count, :keys, :unit) and signals a `user-error' to refuse.  Returning
`ignored' reports the command ignored.  BODY may start with:
  :history nil   neither \"repeat that\" nor a macro records it
  :cursorless    as for `voxmacs-define-action'"
  (declare (indent 2) (doc-string 3))
  (voxmacs--definition 'voxmacs--commands name arglist docstring body))

(defun voxmacs--action (name &optional property)
  "The properties of action NAME, or its PROPERTY."
  (let ((props (cdr (assoc name voxmacs--actions))))
    (if property (plist-get props property) props)))

(defun voxmacs--command (name)
  "The properties of command NAME."
  (cdr (assoc name voxmacs--commands)))

(defvar voxmacs--tables nil
  "Alist of (TABLE . NAMES), what `voxmacs--register-table' registered.")

(defun voxmacs--register-table (table registry entries function doc)
  "Register ENTRIES, each (SPOKEN COMMAND . OPTIONS), in REGISTRY in place
of what TABLE, a symbol, registered before.  Each is `voxmacs-say-SPOKEN',
FUNCTION of COMMAND and OPTIONS, documented by DOC formatted with
COMMAND, with OPTIONS as its properties."
  (dolist (name (alist-get table voxmacs--tables))
    (set registry (assoc-delete-all name (symbol-value registry))))
  (setf (alist-get table voxmacs--tables) nil)
  (pcase-dolist (`(,spoken ,command . ,options) entries)
    (when (or (voxmacs--action spoken) (voxmacs--command spoken))
      (error "voxmacs: %S already means something" spoken))
    (let ((handler (voxmacs--handler-symbol spoken))
          (doc (format doc command)))
      (defalias handler (funcall function command options) doc)
      (voxmacs--register registry spoken (append (list :function handler :calls command
                                                       :command (voxmacs--define-say registry spoken doc))
                                                 options)))
    (push spoken (alist-get table voxmacs--tables))))

;;;; Commands defined at runtime

(defun voxmacs--register-command-rows (table entries)
  "Register ENTRIES, each (SPOKEN COMMAND . OPTIONS), for TABLE as commands
that call COMMAND.  A count said after one is its prefix argument.  With
the option :text FN, the words dictated after it, as FN returns them,
are typed at its first prompt (see `voxmacs-loop-call-with-text').
With :edits t, what COMMAND changes is one voice command for \"scratch
that\"."
  (voxmacs--register-table table 'voxmacs--commands entries
                           (lambda (command options)
                             (let ((typed (plist-get options :text))
                                   (around (and (plist-get options :edits) #'voxmacs--record-changes)))
                               (cl-function
                                (lambda (&key count text &allow-other-keys)
                                  (if typed
                                      (voxmacs-loop-call-with-text command (funcall typed text) around)
                                    (voxmacs-loop-call-command command count around))))))
                           "Call `%s'."))

(defvar voxmacs--command-conditions nil
  "Alist of (TABLE . CONDITION), the tables of `voxmacs-define-commands'.")

(defvar voxmacs--action-conditions nil
  "Alist of (TABLE . CONDITION), the tables of `voxmacs-define-actions'.")

(defvar voxmacs--families nil
  "Alist of (MODE SPOKEN PREFIX SOURCE), the families of
`voxmacs-define-family' whose mode has not been on yet.")

(defun voxmacs-define-commands (table entries &rest options)
  "Make each of ENTRIES, (SPOKEN COMMAND . OPTIONS), a voice command that
calls COMMAND interactively, or the command remapped in its place, with
the options of `voxmacs-custom-commands'; :count t lets a count, its
prefix argument, follow it.  They replace what TABLE, a symbol, defined
before.  With :when CONDITION they are heard only while CONDITION holds
in the selected window's buffer: a symbol names a mode, major or minor,
and a function is called with no arguments.  SPOKEN must not already
mean something."
  (voxmacs--register-command-rows table entries)
  (setf (alist-get table voxmacs--command-conditions) (plist-get options :when))
  (voxmacs--update-slots))

(defun voxmacs-define-family (spoken mode prefix &rest options)
  "Make the commands in MODE's keymap whose names start with PREFIX voice
commands while MODE is on: SPOKEN and the rest of the name, so with
\"merge\", `smerge-mode' and \"smerge-\", `smerge-keep-upper' is
\"merge keep upper\".  :map names the keymap's variable, MODE-map by
default.  For a mode whose keymap is empty, :commands gives the commands
instead, or t for every command named with PREFIX.  The commands are
read when MODE is first on, and skip names that already mean something."
  (voxmacs--register-command-rows mode nil)
  (setq voxmacs--command-conditions (assq-delete-all mode voxmacs--command-conditions))
  (setf (alist-get mode voxmacs--families)
        (list spoken prefix (or (plist-get options :commands) (plist-get options :map)
                                (intern (format "%s-map" mode))))))

(defun voxmacs-family-entries (spoken prefix source)
  "Entries (SPOKEN COMMAND) for the commands named with PREFIX in SOURCE:
a keymap variable, a list of commands, or t for every command."
  (let (entries)
    (cl-flet ((add (command)
                (when (and (symbolp command) (commandp command)
                           (string-prefix-p prefix (symbol-name command)))
                  (when-let* ((rest (voxmacs-commands--spoken (substring (symbol-name command) (length prefix)))))
                    (cl-pushnew (list (concat spoken " " rest) command) entries :test #'equal :key #'car)))))
      (cl-labels ((walk (keymap)
                    (map-keymap (lambda (_ binding) (if (keymapp binding) (walk binding) (add binding)))
                                keymap)))
        (cond ((eq source t) (mapatoms #'add))
              ((consp source) (mapc #'add source))
              ((boundp source) (walk (symbol-value source))))))
    (sort entries (lambda (a b) (string< (car a) (car b))))))

(defun voxmacs--holds-p (condition)
  (cond ((null condition) t)
        ((symbolp condition) (if (boundp condition) (symbol-value condition) (derived-mode-p condition)))
        (t (funcall condition))))

(defvar voxmacs--slot-providers nil
  "Alist of (SLOT . FUNCTION), the slots of `voxmacs-define-slot'.")

(defvar voxmacs--row-slots nil
  "Alist of (SLOT . KIND), the slots `voxmacs-define-slot' fills with rows.")

(defun voxmacs-define-slot (slot &rest options)
  "Fill the vocabulary's SLOT, a string, with the words the function
:words returns, called with no arguments in the selected window's buffer
before each voice command is parsed and after each command.  A slot
whose words change only on an event may return a list it keeps.
With :rows KIND instead, fill it with the words of the rows and
families heard here: KIND is `commands', `counts' (commands that take
a count) or `actions'."
  (let ((kind (plist-get options :rows)))
    (setf (alist-get slot voxmacs--row-slots nil t #'equal) kind)
    (setf (alist-get slot voxmacs--slot-providers nil nil #'equal)
          (if kind (lambda () (voxmacs--heard-words kind)) (plist-get options :words))))
  (voxmacs--update-slots))

(defun voxmacs--row-slot-words (rows)
  "The row slots filled from ROWS, an alist from each kind to its words."
  (mapcar (pcase-lambda (`(,slot . ,kind)) (cons slot (alist-get kind rows))) (reverse voxmacs--row-slots)))

(defvar voxmacs--heard nil
  "The words of the conditional tables heard here, while slots update.")

(defun voxmacs--update-slots ()
  "Fill the slots of `voxmacs-define-slot' for the selected window's
buffer, loading the families whose mode is on there."
  (with-current-buffer (window-buffer (selected-window))
    (dolist (family (copy-sequence voxmacs--families))
      (when (voxmacs--holds-p (car family))
        (voxmacs--load-family family)))
    (let ((voxmacs--heard nil))
      (pcase-dolist (`(,slot . ,provider) voxmacs--slot-providers)
        (let ((words (funcall provider)))
          (unless (equal words (cdr (assoc slot voxmacs-grammar--runtime-slots)))
            (voxmacs-grammar-set-runtime-slot slot words)))))))

(defun voxmacs--heard-words (kind)
  "The words of KIND from the conditional tables heard here."
  (alist-get kind (with-memoization voxmacs--heard
                    (voxmacs--conditional-words (lambda (_ condition) (voxmacs--holds-p condition))))))

(defun voxmacs--family-rows (family)
  "The rows of FAMILY, an entry of `voxmacs--families', whose words mean
nothing yet."
  (pcase-let ((`(,_ ,spoken ,prefix ,source) family))
    (seq-remove (lambda (e) (or (voxmacs--action (car e)) (voxmacs--command (car e))))
                (voxmacs-family-entries spoken prefix source))))

(defun voxmacs--load-family (family)
  "Register the commands of FAMILY, an entry of `voxmacs--families'."
  (let ((mode (car family)))
    (setq voxmacs--families (assq-delete-all mode voxmacs--families))
    (voxmacs--register-command-rows mode (voxmacs--family-rows family))
    (setf (alist-get mode voxmacs--command-conditions) mode)))

(defun voxmacs--conditional-words (keep)
  "The words of the conditional tables for which KEEP of the table and its
condition holds, as an alist from each kind of `voxmacs-define-slot''s
:rows to their sorted words."
  (let (commands counts actions)
    (pcase-dolist (`(,table . ,condition) voxmacs--command-conditions)
      (when (funcall keep table condition)
        (dolist (word (alist-get table voxmacs--tables))
          (if (plist-get (voxmacs--command word) :count) (push word counts) (push word commands)))))
    (pcase-dolist (`(,table . ,condition) voxmacs--action-conditions)
      (when (funcall keep table condition)
        (setq actions (append (alist-get table voxmacs--tables) actions))))
    (list (cons 'commands (sort commands #'string<))
          (cons 'counts (sort counts #'string<))
          (cons 'actions (sort actions #'string<)))))

;;;; Dispatch

(defun voxmacs--parse (text)
  "TEXT parsed in the selected window's buffer, or nil."
  (car (voxmacs--parse-chain text)))

(defun voxmacs--parse-chain (text &optional said)
  "TEXT as a list of (WORDS . COMMAND), as `voxmacs-parse-chain' reads
it, or nil: read from SAID, its commands as the helper parsed them, or
parsed now in the selected window's buffer."
  (if said
      (voxmacs-parse-commands said)
    (voxmacs-commands-ensure)
    (voxmacs--update-slots)
    (with-current-buffer (window-buffer (selected-window))
      (voxmacs-parse-chain text (voxmacs-listening-vocabulary)))))

(defvar voxmacs--chain nil
  "The chain whose next command waits to run, or nil.  A chain is a plist:
:rest, the commands left, each (WORDS . COMMAND); :total, how many it
has; and :hats, (HAT . MARKERS) for each hat it names, as they were when
it was heard.")

(defvar voxmacs--chain-next nil
  "The event or queue entry of `voxmacs--chain''s next command.")

(defvar voxmacs--chain-note nil
  "Added to the report of a refused command in a chain.")

(defun voxmacs--chain-waiting-p ()
  "Whether a chain's next command is still queued."
  (when-let* ((next voxmacs--chain-next))
    (or (memq next voxmacs--queue)
        (seq-some (lambda (e) (or (eq e next) (eq (cdr-safe e) next))) unread-command-events))))

(defun voxmacs--chain-note (chain)
  "The note for a refused command of CHAIN, or nil when none is left."
  (when-let* ((left (length (plist-get chain :rest)))
              ((> left 0)))
    (format " (command %d of %d; %d dropped)" (- (plist-get chain :total) left) (plist-get chain :total) left)))

(defun voxmacs--end-chain (chain)
  "Release CHAIN's hat markers."
  (pcase-dolist (`(,_ . (,beg . ,end)) (plist-get chain :hats))
    (set-marker beg nil)
    (set-marker end nil))
  (when (eq chain voxmacs--chain)
    (setq voxmacs--chain nil voxmacs--chain-next nil)))

(defun voxmacs--drop-chain ()
  "Drop the waiting chain's commands, for a command the command loop ran
that was refused.  Return the note for its report."
  (when (voxmacs--chain-waiting-p)
    (let ((next voxmacs--chain-next)
          (chain voxmacs--chain))
      (setq voxmacs--queue (delq next voxmacs--queue)
            unread-command-events (seq-remove (lambda (e) (or (eq e next) (eq (cdr-safe e) next)))
                                              unread-command-events))
      (prog1 (voxmacs--chain-note chain)
        (voxmacs--end-chain chain)))))

(setq voxmacs-loop-refused-function #'voxmacs--drop-chain)

(defun voxmacs--hats-of (command)
  "The hats COMMAND names, each (COLOR LETTER SHAPE)."
  (let (hats)
    (named-let walk ((x command))
      (when (consp x)
        (when (and (keywordp (car x)) (plist-get x :letter) (plist-member x :color))
          (push (list (plist-get x :color) (plist-get x :letter) (plist-get x :shape)) hats))
        (while (consp x)
          (walk (car x))
          (setq x (cdr x)))))
    hats))

(defun voxmacs--snapshot-hats (commands)
  "(HAT . MARKERS) for each hat COMMANDS name that is on the screen now."
  (delq nil (mapcar (lambda (hat)
                      (when-let* ((region (voxmacs-hats-resolve (nth 0 hat) (voxmacs-grammar-letter-char (nth 1 hat))
                                                                (nth 2 hat))))
                        ;; Text inserted at either edge stays outside.
                        (cons hat (cons (copy-marker (car region) t) (copy-marker (cdr region))))))
                    (delete-dups (mapcan #'voxmacs--hats-of commands)))))

(defun voxmacs--run (text &optional chain)
  "Run the voice command TEXT, or the next command of CHAIN, whose words
are TEXT.  CHAIN may instead be (:said SAID), TEXT's commands as the
helper parsed them.  A chain's commands run one at a time: each queues
the next once it succeeds, so a prompt it opens reads the rest, and a
refusal drops the rest.  Return the `voxmacs-say-' command, or nil when
TEXT is not a command."
  (with-current-buffer (window-buffer (selected-window))
    (let* ((said (plist-get chain :said))
           (voxmacs--answer (plist-get chain :answer))
           (run-hats (plist-get chain :run-hats))
           (chain (unless (plist-member chain :said) chain))
           (commands (if chain (list (pop (plist-get chain :rest))) (voxmacs--parse-chain text said))))
      (when (and (not chain) (cdr commands))
        (setq chain (list :rest (cdr commands) :total (length commands)
                          :hats (unless run-hats (voxmacs--snapshot-hats (mapcar #'cdr commands)))
                          :answer voxmacs--answer :run-hats run-hats)
              text (caar commands)))
      (when (and voxmacs--chain (not (eq chain voxmacs--chain)))
        (voxmacs--end-chain voxmacs--chain))
      (setq voxmacs--chain nil voxmacs--chain-next nil)
      (pcase-let* ((`(,words . ,cmd) (car commands))
                   (props (cond ((plist-get cmd :action) (voxmacs--action (plist-get cmd :action)))
                                ((plist-get cmd :phony) '(:function voxmacs--run-phony :history nil))
                                ((plist-get cmd :refused) '(:function voxmacs--refuse :history nil))
                                (t (voxmacs--command (plist-get cmd :command)))))
                   (rest (plist-get chain :rest)))
        (if (null cmd)
            (voxmacs--report text (if (eq voxmacs-state 'asleep) 'ignored 'rejected)
                             (unless (eq voxmacs-state 'asleep) "not a command: %S") text)
          (let* ((voxmacs--chain-hats (plist-get chain :hats))
                 (voxmacs--run-hats (or run-hats (plist-get chain :run-hats)))
                 (voxmacs--chain-note (voxmacs--chain-note chain))
                 (result (voxmacs--run-parsed words cmd props)))
            (unless (and (plist-member props :history) (not (plist-get props :history)))
              ;; Also from a prompt, where no command loop would set it.
              (setq last-repeatable-command (plist-get props :command)
                    voxmacs--spoken (cons (plist-get props :command) words)))
            (cond ((and rest (not (eq result 'failed))) (voxmacs--run-next-of chain))
                  (chain (voxmacs--end-chain chain))))
          (plist-get props :command))))))

(cl-defun voxmacs--refuse (&key message &allow-other-keys)
  "Refuse a command whose words could not be read, saying MESSAGE."
  (user-error "%s" message))

(cl-defun voxmacs--run-phony (&key rule words &allow-other-keys)
  "Run the user's phony RULE, said as WORDS, as phony evaluates it, as
one voice command.  An error in it refuses the command."
  (pcase-let ((`(,ast . ,grammar) (or (voxmacs-grammar-parse-user rule words (voxmacs-listening-vocabulary))
                                      (user-error "`%s' does not take \"%s\"" rule words))))
    (condition-case err
        (voxmacs--record-changes (lambda () (voxmacs-compat-evaluate-ast ast grammar)))
      (error (user-error "%s" (error-message-string err)))))
  nil)

(defvar voxmacs--phony-evaluation-function #'phony-generate-event
  "`phony-ast-evaluation-function' before `voxmacs-mode' set it.")

(defun voxmacs--evaluate-phony (ast)
  "Run AST, from phony's own parse: a voxmacs command as if heard, any
other as `voxmacs--phony-evaluation-function' does."
  (if (voxmacs-phony-template-p (voxmacs-compat-ast-rule ast) (voxmacs-compat-exported-grammar))
      (voxmacs--run (string-join (seq-filter #'stringp (flatten-tree ast)) " "))
    (funcall voxmacs--phony-evaluation-function ast)))

(defun voxmacs--run-next-of (chain)
  "Queue CHAIN's next command before any other waiting voice command."
  (let ((next (list 'voxmacs-say (car (car (plist-get chain :rest))) chain)))
    (if voxmacs-loop--queued
        (voxmacs-loop-next next)
      (setq next (cons (cadr next) chain)
            voxmacs--queue (cons next voxmacs--queue)))
    (setq voxmacs--chain chain voxmacs--chain-next next)))

(defun voxmacs--run-parsed (text cmd props)
  "Run CMD, parsed from TEXT, whose definition has PROPS, and report it.
Return how it went, as `voxmacs--dispatch' does."
  (let ((action (plist-get cmd :action))
        (voxmacs-running-function (plist-get props :command)))
    (voxmacs--dispatch text (lambda ()
                              (cond (action (voxmacs--run-action action (cddr cmd)))
                                    (props (apply (plist-get props :function) (cddr cmd)))
                                    (t (user-error "no command %s" (plist-get cmd :command))))))))

(defun voxmacs--dispatch (text fn)
  "Call FN for the command TEXT, report how it went and return that:
`executed', `ignored' or `failed'."
  (let ((result 'failed))
    (condition-case err
        (setq result (if (eq (funcall fn) 'ignored) 'ignored 'executed))
      (user-error (voxmacs--report text 'failed "%s" (error-message-string err)))
      (quit (voxmacs--report text 'failed)
            (signal (car err) (cdr err))))
    (unless (eq result 'failed) (voxmacs--report text result))
    result))

(defun voxmacs--edit (fn &optional buffers flash)
  "Call FN as one voice command, undone as one step in the current buffer
and BUFFERS.  FN returns marker pairs (BEG . END) around what \"that\"
names afterwards.  FLASH, marker pairs about to be removed, are
highlighted first when this runs as `voxmacs-voice-command'; a command
answering a prompt edits at once."
  (when (and flash voxmacs-loop--queued (> voxmacs-flash-duration 0))
    (let ((overlays (voxmacs--highlight flash 'voxmacs-flash)))
      (unwind-protect (progn (redisplay) (sleep-for voxmacs-flash-duration))
        (mapc #'delete-overlay overlays))))
  (let* ((buffers (delete-dups (cons (current-buffer) buffers)))
         (ticks (mapcar #'buffer-chars-modified-tick buffers))
         (cursor (if (use-region-p) (region-beginning) (point))))
    (voxmacs--undoable buffers (lambda () (setq voxmacs--that (funcall fn))))
    (voxmacs--show-changes cursor (seq-filter (lambda (r)
                                         (let* ((b (marker-buffer (car r)))
                                                (i (seq-position buffers b)))
                                           (and b (or (null i) (/= (buffer-chars-modified-tick b) (nth i ticks))))))
                                       voxmacs--that)))
  nil)

(defun voxmacs--highlight (regions face)
  "Overlays with FACE on REGIONS, marker pairs."
  (mapcar (lambda (r)
            (let ((ov (make-overlay (car r) (cdr r) (marker-buffer (car r)))))
              (overlay-put ov 'face face)
              ov))
          regions))

(defun voxmacs--shown-p (pos buffer)
  "Whether a window shows POS in BUFFER, or will once it follows point."
  (with-current-buffer buffer
    (seq-some (lambda (w)
                (or (= pos (window-point w))
                    (and (>= pos (window-start w))
                         (< pos (save-excursion
                                  (goto-char (window-start w))
                                  (vertical-motion (window-body-height w) w)
                                  (point))))))
              (get-buffer-window-list buffer nil 'visible))))

(defun voxmacs--show-changes (cursor regions)
  "Highlight REGIONS, marker pairs around changed text, other than text
typed at CURSOR, and say where the first is when no window shows it."
  (let ((typed (lambda (r) (and (eq (marker-buffer (car r)) (current-buffer))
                                (= (car r) cursor) (= (cdr r) (point))))))
    (when (> voxmacs-changed-duration 0)
      (when-let* ((overlays (voxmacs--highlight (seq-remove (lambda (r) (or (= (car r) (cdr r)) (funcall typed r))) regions)
                                                'voxmacs-changed)))
        (run-with-timer voxmacs-changed-duration nil #'mapc #'delete-overlay overlays)))
    (when-let* ((hidden (seq-find (lambda (r) (not (voxmacs--shown-p (car r) (marker-buffer (car r))))) regions)))
      (let ((buffer (marker-buffer (car hidden))))
        (message "voxmacs: changed line %d%s"
                 (with-current-buffer buffer (line-number-at-pos (car hidden)))
                 (if (eq buffer (window-buffer)) "" (format " of %s" (buffer-name buffer))))))))

(defun voxmacs--type (string)
  "Insert STRING at point, replacing an active region.  Return markers
around it."
  (voxmacs-dictate-delete-selection)
  (let ((beg (point-marker)))
    (insert string)
    (cons beg (point-marker))))

(defun voxmacs--type-command (string)
  "Type STRING as one voice command."
  (voxmacs--edit (lambda () (list (voxmacs--type string)))))

;;;; Running actions

(defun voxmacs--run-action (action spec)
  "Resolve the targets in SPEC, a parsed action plist, and run ACTION."
  (let ((props (or (voxmacs--action action) (user-error "no action %s" action)))
        (dest-spec (plist-get spec :destination)))
    (cond
     ((plist-get props :redirect)
      (pcase-let ((`(,redirected . ,command) (funcall (plist-get props :redirect) spec)))
        (voxmacs--run-action redirected command)))
     ((and (plist-get props :accepts-text) (voxmacs--text-of spec))
      (let ((content (voxmacs--text-of spec))
            (dests (if dest-spec (voxmacs--pieces dest-spec) (voxmacs--here))))
        (voxmacs--edit (lambda () (voxmacs--put content (plist-get spec :position) dests))
                       (mapcar #'cursorfree-buffer dests))))
     ((voxmacs--store dest-spec)
      (funcall (plist-get (voxmacs--store dest-spec) :write) (voxmacs--joined (voxmacs--pieces spec)) dest-spec)
      (when-let* ((after (plist-get props :after-store)))
        (voxmacs--run-action after (voxmacs--without spec '(:destination :position)))))
     ((or (voxmacs--store spec) (voxmacs--store dest-spec))
      (user-error "%s is not in a buffer" (plist-get (if (voxmacs--store spec) spec dest-spec) :mark)))
     (t (voxmacs--run-targets action props spec)))))

(defun voxmacs--run-targets (action props spec)
  (let* ((spec (voxmacs--infer-its (funcall (or (plist-get props :spec) #'identity) spec)))
         (targets (voxmacs--pieces spec))
         (dest-spec (plist-get spec :destination))
         (dest (and dest-spec (voxmacs--pieces dest-spec))))
    (cond
     ((and (null targets) (plist-get props :on-nothing))
      (funcall (plist-get props :on-nothing))
      nil)
     ((or (null targets) (and dest-spec (null dest)))
      (user-error "nothing to %s" action))
     ((and (plist-get props :needs-content)
           (seq-some (lambda (tg) (and (not (voxmacs-scopes-prop tg :position))
                                       (not (voxmacs-scopes-line-p (voxmacs-scopes-prop tg :scope)))
                                       (let ((r (voxmacs--region tg))) (= (car r) (cdr r)))))
                     targets))
      (user-error "nothing to %s here" action))
     ((and (plist-get props :cursor) (cdr (delete-dups (mapcar #'cursorfree-buffer targets))))
      (user-error "%s" "cursors can't span buffers"))
     ((when-let* ((check (plist-get props :check)))
        (when-let* ((why (funcall check targets))) (user-error "%s" why))))
     ((plist-get props :direct)
      (funcall (plist-get props :function) targets)
      nil)
     (t
      (pcase-let* ((`(,targets . ,flash)
                    (if-let* ((prepare (plist-get props :prepare)))
                        (funcall prepare targets)
                      (cons targets (and (plist-get props :flash) (mapcar #'voxmacs--region targets)))))
                   (context (list :position (plist-get spec :position)
                                  :dests (or dest (when-let* ((f (plist-get props :default-dests))) (funcall f)))
                                  :name (plist-get spec :name)
                                  :snippet (plist-get spec :snippet)
                                  :formatter (plist-get spec :formatter))))
        (voxmacs--edit (lambda () (voxmacs--act-on props targets context))
                       (mapcar #'cursorfree-buffer (append targets (plist-get context :dests)))
                       flash))))))

(defun voxmacs--markers (region)
  "Markers around REGION that grow with text inserted at its end."
  (cons (copy-marker (car region)) (copy-marker (cdr region) t)))

(defvar voxmacs--named nil
  "What the running action passed to `voxmacs-that'.")

(defun voxmacs-that (regions)
  "Have \"that\" name REGIONS, marker pairs, after the running action
instead of its targets.  Return REGIONS."
  (setq voxmacs--named regions))

(defun voxmacs--act-on (props sources context)
  "Call the action with PROPS on SOURCES with CONTEXT, the plist of its
keywords.  Return markers around each region \"that\" names afterwards."
  (let ((that (mapcar (lambda (s) (voxmacs--markers (voxmacs--region s))) sources))
        (context (if (plist-get props :here) (append (list :here (voxmacs--here)) context) context)))
    (when (plist-get props :cursor)
      (push-mark nil t)
      (when (bound-and-true-p multiple-cursors-mode) (multiple-cursors-mode 0))
      (voxmacs--focus (cursorfree-buffer (car sources)))
      (when (bound-and-true-p multiple-cursors-mode) (multiple-cursors-mode 0)))
    (when (plist-get props :source)
      (setq voxmacs--source (mapcar (lambda (s) (voxmacs--markers (voxmacs--region s))) sources)))
    (let ((voxmacs--named nil))
      (apply (plist-get props :function) sources context)
      (or voxmacs--named that))))

(defun voxmacs--focus (buffer)
  "Select a window showing BUFFER and make it current."
  (unless (eq buffer (window-buffer))
    (if-let* ((window (get-buffer-window buffer)))
        (select-window window)
      (switch-to-buffer buffer)))
  (set-buffer buffer))

(defun voxmacs--put (content position dests)
  "Put CONTENT at each of DESTS, replacing it or POSITION \"after\" or
\"before\" it.  Return markers around each copy."
  (mapcar
   (lambda (dest)
     (let* ((dest (voxmacs-scopes-with-separator dest))
            (dest-region (cursorfree-content-region dest))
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

;;;; For the user's phony rules

;; As Cursorless's public Talon API: the rules `voxmacs-target' and
;; `voxmacs-destination' say targets, and these functions act on their
;; values.  All a user's command does is one voice command.

(phony-defun voxmacs-destination ((position voxmacs-position) (target voxmacs-target))
  "Where `voxmacs-insert' puts text: \"to\" a target, replacing it, or
\"before\" or \"after\" it."
  :module voxmacs :interactive nil
  (list :position position :target target))

(defun voxmacs--user-pieces (target)
  "The pieces the `voxmacs-target' value TARGET names, or refuse."
  (let ((spec (voxmacs--infer-its (voxmacs-grammar-target target))))
    (when (voxmacs--store spec) (user-error "%s is not in a buffer" (plist-get spec :mark)))
    (or (voxmacs--pieces spec) (user-error "nothing there"))))

(defun voxmacs-regions (target)
  "The regions TARGET, a `voxmacs-target' value, names: a list of (BEG
. END), one per target, so \"air and bomb\" is two."
  (mapcar #'voxmacs--region (voxmacs--user-pieces target)))

(defun voxmacs-get-text-list (target)
  "The text of each target TARGET, a `voxmacs-target' value, names."
  (mapcar #'cursorfree-get (voxmacs--user-pieces target)))

(defun voxmacs-get-text (target)
  "The text TARGET, a `voxmacs-target' value, names, several targets
joined as \"copy\" joins them."
  (voxmacs--joined (voxmacs--user-pieces target)))

(defun voxmacs-command (action target)
  "Run the voxmacs ACTION, named as `voxmacs-define-action' names it
\(\"chuck\"), on TARGET, a `voxmacs-target' value."
  (voxmacs--run-action action (voxmacs-grammar-target target)))

(defun voxmacs-insert (destination text)
  "Put TEXT at DESTINATION, a `voxmacs-destination' value."
  (let ((dests (voxmacs--user-pieces (plist-get destination :target))))
    (voxmacs--edit (lambda () (voxmacs--put text (plist-get destination :position) dests))
                   (mapcar #'cursorfree-buffer dests))))

(defun voxmacs-reformat (target formatter)
  "Reformat what TARGET, a `voxmacs-target' value, names with FORMATTER,
a word of the formatter slot (\"snake\")."
  (voxmacs--run-action "format" (append (voxmacs-grammar-target target)
                                        (list :formatter formatter))))

(provide 'voxmacs-actions)
;;; voxmacs-actions.el ends here
