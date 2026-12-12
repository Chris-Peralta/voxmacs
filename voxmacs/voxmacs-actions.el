;;; voxmacs-actions.el --- Command executor for voxmacs -*- lexical-binding: t -*-

;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:

;; Runs parsed commands from the selected window's buffer.  A command
;; (`voxmacs-define-command') takes the fields the grammar fills; an
;; action, a command whose meanings name it, goes to the handler of
;; actions a command set gives, `voxmacs-action-function'.  Each has a
;; handler, which signals a `user-error' to refuse, and a command named
;; after its words, `voxmacs-say-chuck' or `voxmacs-say-scratch-that',
;; which a voice command counts as and M-x runs, an action on the
;; selection.

;;; Code:

(require 'cl-lib)
(require 'voxmacs-grammar)
(require 'voxmacs-parse)
(require 'voxmacs-loop)
(require 'voxmacs-history)

(defvar-local voxmacs-vocabulary nil
  "Vocabulary used while awake in this buffer, a key of `templates' in the
vocabulary file.  nil picks the first that `voxmacs-vocabulary-functions'
gives, or `awake'.")

(defvar voxmacs-vocabulary-functions nil
  "Functions called in a buffer with no arguments, the first to return
non-nil naming the vocabulary it is heard with while awake, rather than
`awake'.  A command set names its code vocabulary with one.")

(defvar voxmacs-mixed-vocabularies nil
  "Alist of (AWAKE . MIXED): the vocabulary that hears both commands and
dictation in mixed mode in place of AWAKE, rather than `mixed'.")

(defun voxmacs--named-vocabulary ()
  (and (not voxmacs-vocabulary)
       (run-hook-with-args-until-success 'voxmacs-vocabulary-functions)))

(defun voxmacs-buffer-vocabulary ()
  (or voxmacs-vocabulary (voxmacs--named-vocabulary) 'awake))

(defun voxmacs-awake-vocabulary ()
  "The vocabulary while awake: that of the selected window's buffer, or
the one `voxmacs-vocabulary-functions' names for another visible
window's, since what that window shows can be a target.  A prompt keeps
the vocabulary of the window it was opened from."
  (with-current-buffer (window-buffer (or (minibuffer-selected-window) (selected-window)))
    (let ((own (voxmacs-buffer-vocabulary)))
      (or (and (eq own 'awake) (not voxmacs-vocabulary)
               (seq-some (lambda (w) (with-current-buffer (window-buffer w) (voxmacs--named-vocabulary)))
                         (window-list-1 nil 'nomini 'visible)))
          own))))

(defvar voxmacs-state 'awake
  "Core listening state: `awake' or `asleep'.")

(defvar voxmacs-speech-mode 'command
  "What awake speech is taken as, as in Talon: `command' (commands only),
`dictation' (everything typed but dictation mode's commands) or `mixed'
\(commands, and anything else typed).")

(defvar voxmacs-dictation-available t
  "Nil when the helper has no dictation model, which dictation needs.")

(defvar voxmacs-speech-mode-change-hook nil
  "Hook run when `voxmacs-speech-mode' changes, before
`voxmacs-state-change-functions'.")

(defvar voxmacs-state-change-functions nil
  "Functions called with the new state after `voxmacs-state' or
`voxmacs-speech-mode' changes.")

(defun voxmacs-listening-vocabulary ()
  "The vocabulary for the current state and speech mode."
  (cond ((eq voxmacs-state 'asleep) 'asleep)
        ((eq voxmacs-speech-mode 'dictation) 'dictation)
        ((eq voxmacs-speech-mode 'mixed)
         (alist-get (voxmacs-awake-vocabulary) voxmacs-mixed-vocabularies 'mixed))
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
    (setq voxmacs-speech-mode mode)
    (run-hooks 'voxmacs-speech-mode-change-hook)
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

(defun voxmacs-execute (text &optional said answer snapshot)
  "Run command TEXT in the selected window's buffer.  SAID is its
commands as the helper parsed them; without it, TEXT is parsed now.
ANSWER is passed to `voxmacs--answer-function' with each command's
report.  SNAPSHOT, from `voxmacs-screen-snapshot-function', is the
screen when an earlier part of the utterance ran.
When Emacs is idle, TEXT runs as a command, `voxmacs-voice-command', so
command hooks and keyboard macros see it.  Otherwise it runs now, so it
can answer a running command's prompt."
  (voxmacs-loop--events)
  (cond ((voxmacs--idle-p) (voxmacs--say-later text said answer snapshot))
        ((and defining-kbd-macro (not executing-kbd-macro) (minibufferp (window-buffer (selected-window)))
              (voxmacs--parse-chain text said))
         ;; Recorded as said, so playing the macro says it in the prompt;
         ;; the keys it presses stay out.
         (store-kbd-macro-event (list 'voxmacs-say text))
         (let ((voxmacs-loop--queued 0)) (voxmacs--execute-now text said answer snapshot)))
        (t (voxmacs--execute-now text said answer snapshot))))

(defun voxmacs--said-plist (said answer snapshot)
  `(:said ,said ,@(when answer (list :answer answer)) ,@(when snapshot (list :snapshot snapshot))))

(defun voxmacs--event (text said &optional answer snapshot)
  "The event that runs TEXT, whose commands the helper parsed as SAID."
  (if (or said answer)
      (list 'voxmacs-say text (voxmacs--said-plist said answer snapshot))
    (list 'voxmacs-say text)))

(defun voxmacs--say-later (text &optional said answer snapshot)
  "Queue TEXT, parsed as SAID, for the command loop.  Text that is not a
command is reported now instead, leaving `last-command' and any keyboard
macro alone."
  (voxmacs-loop--events)
  (if (voxmacs--parse-chain text said)
      (setq unread-command-events (append unread-command-events (list (voxmacs--event text said answer snapshot))))
    (voxmacs--execute-now text said answer snapshot)))

(defun voxmacs--execute-now (text &optional said answer snapshot)
  (setq voxmacs--queue (append voxmacs--queue (list (if (or said answer)
                                                         (cons text (voxmacs--said-plist said answer snapshot))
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
  "Alist of (NAME . PROPERTIES), the actions a command set registered.")

(defvar voxmacs-action-function nil
  "Function of an action's name and its plist after the name, as
`voxmacs-parse-command' reads it, that runs it.  The plist is nil when
the action's command runs it from M-x, on the selection.  A command set
with actions gives it.")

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
    (run-hook-with-args 'voxmacs-loop-command-functions (list fn) voxmacs-loop--events-mode)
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
                         (list :action name)
                       (append (list :command name) (and arg (list :count (prefix-numeric-value arg)))))
                (cdr (assoc name (symbol-value registry)))))))))

(defun voxmacs--find-definition (fn)
  "Move to the definition that made FN in this buffer, for
`find-function'."
  (re-search-forward (format "^(voxmacs-define-[a-z]+ %S" (get fn 'voxmacs-name)) nil t))

(defun voxmacs--register (registry name props)
  (when (assoc name (symbol-value (if (eq registry 'voxmacs--actions) 'voxmacs--commands 'voxmacs--actions)))
    (error "voxmacs: %S is both an action and a command" name))
  (setf (alist-get name (symbol-value registry) nil nil #'equal) props))

(defmacro voxmacs-define-command (name arglist docstring &rest body)
  "Define the command NAME, the words the vocabulary names it by, and the
command `voxmacs-say-NAME', whose prefix argument is the count.  BODY
takes the keywords ARGLIST names from the fields the grammar fills, such
as :count, and signals a `user-error' to refuse.  Returning `ignored'
reports the command ignored.  BODY may start with properties, a command
set's own or:
  :history nil   neither `repeat' nor a macro records it"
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
  "Alist of (TABLE . CONDITION), the tables of actions a command set
registered with `voxmacs--register-table', heard while CONDITION holds.")

(defvar voxmacs--families nil
  "Alist of (MODE SPOKEN PREFIX SOURCE), the families of
`voxmacs-define-family' whose mode has not been on yet.")

(defun voxmacs-define-commands (table entries &rest options)
  "Make each of ENTRIES, (SPOKEN COMMAND . OPTIONS), a voice command that
calls COMMAND interactively, or the command remapped in its place, with
the options `voxmacs--register-command-rows' takes; :count t lets a
count, its prefix argument, follow it.  They replace what TABLE, a
symbol, defined before.  With :when CONDITION they are heard only while
CONDITION holds in the selected window's buffer: a symbol names a mode,
major or minor, and a function is called with no arguments.  SPOKEN
must not already mean something."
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

(defvar voxmacs-command-spoken-function
  (lambda (name) (and (string-match-p "\\`[a-z]+\\(-[a-z]+\\)*\\'" name) (string-replace "-" " " name)))
  "Function from part of a command's name to the words a family says it
with, or nil when it says none.")

(defun voxmacs-family-entries (spoken prefix source)
  "Entries (SPOKEN COMMAND) for the commands named with PREFIX in SOURCE:
a keymap variable, a list of commands, or t for every command."
  (let (entries)
    (cl-flet ((add (command)
                (when (and (symbolp command) (commandp command)
                           (string-prefix-p prefix (symbol-name command)))
                  (when-let* ((rest (funcall voxmacs-command-spoken-function (substring (symbol-name command) (length prefix)))))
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
    (voxmacs--update-slots)
    (with-current-buffer (window-buffer (selected-window))
      (voxmacs-parse-chain text (voxmacs-listening-vocabulary)))))

(defvar voxmacs--chain nil
  "The chain whose next command waits to run, or nil.  A chain is a plist:
:rest, the commands left, each (WORDS . COMMAND); :total, how many it
has; and :snapshot, what `voxmacs-chain-snapshot-function' gave when it
was heard.")

(defvar voxmacs-chain-snapshot-function #'ignore
  "Function of a chain's commands, as `voxmacs-parse-command' reads them,
giving what a command set keeps of the screen as it was when the chain
was heard, which its later commands may change.  It is
`voxmacs-chain-snapshot' while they run.  voxmacs releases its markers
when the chain ends.")

(defvar voxmacs-chain-snapshot nil
  "What `voxmacs-chain-snapshot-function' gave for the running chain.")

(defvar voxmacs-screen-snapshot-function #'ignore
  "Function giving what a command set keeps of the screen as it was when
voxmacs ran its first phrase of an utterance that went to other clients
too.  It is `voxmacs-run-snapshot' while the utterance's later phrases
run.  voxmacs releases its markers when it forgets the utterance.")

(defvar voxmacs-run-snapshot nil
  "What `voxmacs-screen-snapshot-function' gave for the utterance a phrase
running is of, while voxmacs keeps it.")

(defvar voxmacs--chain-snapshots nil
  "(CHAIN . SNAPSHOT) for each utterance whose later phrases may still name
the screen as it was at voxmacs's first; a keyboard macro replaying one
after it is forgotten finds the screen as it is.")

(defun voxmacs-release-snapshot (snapshot)
  "Release the markers in SNAPSHOT."
  (dolist (marker (flatten-tree snapshot))
    (when (markerp marker) (set-marker marker nil))))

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
  "Release CHAIN's snapshot."
  (voxmacs-release-snapshot (plist-get chain :snapshot))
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
           (run-snapshot (plist-get chain :snapshot))
           (chain (unless (plist-member chain :said) chain))
           (commands (if chain (list (pop (plist-get chain :rest))) (voxmacs--parse-chain text said))))
      (when (and (not chain) (cdr commands))
        (setq chain (list :rest (cdr commands) :total (length commands)
                          :snapshot (unless run-snapshot (funcall voxmacs-chain-snapshot-function (mapcar #'cdr commands)))
                          :answer voxmacs--answer :run-snapshot run-snapshot)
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
          (let* ((voxmacs-chain-snapshot (plist-get chain :snapshot))
                 (voxmacs-run-snapshot (let ((snapshot (or run-snapshot (plist-get chain :run-snapshot))))
                                         (and (rassq snapshot voxmacs--chain-snapshots) snapshot)))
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
                              (cond (action (funcall (or voxmacs-action-function (user-error "no action %s" action))
                                                     action (cddr cmd)))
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

(provide 'voxmacs-actions)
;;; voxmacs-actions.el ends here
