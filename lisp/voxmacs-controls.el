;;; voxmacs-controls.el --- The voice commands besides actions -*- lexical-binding: t -*-

;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:

;; Every command that is not an action on targets, each defined once
;; with `voxmacs-define-command' under the words that name it: state
;; and modes, undo, repeat and macros, typing and keys, Emacs commands,
;; dictation, windows and tabs.

;;; Code:

(require 'cl-lib)
(require 'voxmacs-actions)
(require 'voxmacs-commands)
(require 'voxmacs-dictate)
(declare-function Info-find-file "info")

(defvar voxmacs--recent nil
  "Phrases typed in dictation, newest first.")

(defvar voxmacs--macros nil
  "Saved keyboard macros: (SPOKEN-NAME . EVENTS).")

(defcustom voxmacs-macros-file (locate-user-emacs-file "voxmacs-macros.eld")
  "File holding the voice macros \"macro save as\" names."
  :type 'file
  :group 'voxmacs)

(defun voxmacs-load-macros ()
  "Read the saved macros from `voxmacs-macros-file'.  A macro saved as a
list of phrases, as before keyboard macros, says them."
  (setq voxmacs--macros
        (mapcar (pcase-lambda (`(,name . ,macro))
                  (cons name (if (listp macro) (vconcat (mapcar (lambda (text) (list 'voxmacs-say text)) macro)) macro)))
                (voxmacs-read-saved voxmacs-macros-file))))

(voxmacs-define-slot "macro" :words (lambda () (mapcar #'car voxmacs--macros)))

(defconst voxmacs--abbreviations
  '(("argument" . "arg") ("arguments" . "args") ("attribute" . "attr") ("boolean" . "bool")
    ("buffer" . "buf") ("character" . "char") ("configuration" . "config") ("context" . "ctx")
    ("database" . "db") ("directory" . "dir") ("document" . "doc") ("environment" . "env")
    ("error" . "err") ("expression" . "expr") ("function" . "func") ("index" . "idx")
    ("information" . "info") ("initialize" . "init") ("iterator" . "iter") ("length" . "len")
    ("library" . "lib") ("maximum" . "max") ("message" . "msg") ("minimum" . "min")
    ("number" . "num") ("object" . "obj") ("parameter" . "param") ("pointer" . "ptr")
    ("previous" . "prev") ("reference" . "ref") ("request" . "req") ("response" . "resp")
    ("source" . "src") ("temporary" . "temp") ("utilities" . "utils") ("value" . "val")
    ("variable" . "var"))
  "The abbreviations voxmacs ships, as (SPOKEN . TEXT).")

(defcustom voxmacs-abbreviations nil
  "Abbreviations \"brief <spoken>\" types, as (SPOKEN . TEXT), added to
and overriding those voxmacs ships."
  :type '(alist :key-type string :value-type string)
  :group 'voxmacs)

(voxmacs-define-slot "abbreviation"
                     :words (lambda ()
                              (delete-dups (mapcar #'car (append voxmacs-abbreviations voxmacs--abbreviations)))))

(defcustom voxmacs-split-resize-lines 5
  "Lines or columns \"split grow\", \"split shrink\", \"split widen\" and
\"split narrow\" take without a number."
  :type 'natnum
  :group 'voxmacs)

;;;; State and modes

(voxmacs-define-command "wake" ()
  "Start listening for commands."
  :history nil
  (voxmacs-set-state 'awake))

(voxmacs-define-command "sleep now" ()
  "Stop listening for anything but the wake phrase."
  :history nil
  (voxmacs-set-state 'asleep))

(voxmacs-define-command "cancel cancel" ()
  "Throw the utterance away."
  :history nil
  'ignored)

(voxmacs-define-command "command mode" ()
  "Take awake speech as commands only."
  :history nil
  (voxmacs-set-speech-mode 'command))

(voxmacs-define-command "dictation mode" ()
  "Type everything said, but dictation mode's commands."
  :history nil
  (voxmacs-set-speech-mode 'dictation))

(voxmacs-define-command "mixed mode" ()
  "Run commands, and type anything else said."
  :history nil
  (voxmacs-set-speech-mode 'mixed))

(defun voxmacs--force (spoken)
  "Force the language SPOKEN names in the selected buffer, or with nil
go back to its major mode's."
  (let ((name (and spoken (voxmacs-grammar-language spoken))))
    (when (and name (not (voxmacs-languages-mode name)))
      (user-error "no mode for %s here" spoken))
    (with-current-buffer (window-buffer (or (minibuffer-selected-window) (selected-window)))
      (setq voxmacs-language name))))

(voxmacs-define-command "force" (&key language)
  "Edit the selected buffer as LANGUAGE, as inside a code block."
  :cursorless '("force python" "sets the language everywhere" "sets it for the current buffer, and only for languages Emacs has a mode for")
  (voxmacs--force language))

(voxmacs-define-command "clear language mode" ()
  "Go back to the selected buffer's own language."
  (voxmacs--force nil))

;;;; Undo, repeat and macros

(voxmacs-define-command "scratch that" ()
  "Undo the last voice command, in every buffer it changed."
  :cursorless '(nil "undoes the last thing you dictated" "undoes the last voice command in every buffer it changed, and won't do anything if you've typed in one of them since")
  (voxmacs--replay 'voxmacs--history 'voxmacs--redo "undo"))

(voxmacs-define-command "redo that" ()
  "Redo what \"scratch that\" undid."
  :cursorless '(nil "(Talon) redoes the last undo" "redoes the last \"scratch that\" in every buffer it changed, until you say another command")
  (voxmacs--replay 'voxmacs--redo 'voxmacs--history "redo"))

(defvar voxmacs--repeated nil
  "(COMMAND . ARG): the typed command \"again\" last ran, with the prefix
argument it was typed with.")

(defun voxmacs--repeat (n)
  "Run the last command N more times, typed or spoken."
  (let* ((command (if (eq last-repeatable-command 'repeat)
                      (bound-and-true-p repeat-previous-repeated-command)
                    last-repeatable-command))
         (arg (if (eq command (car voxmacs--repeated)) (cdr voxmacs--repeated) last-prefix-arg))
         (char (with-current-buffer (window-buffer (selected-window)) (char-before))))
    (cond ((and command (eq command (car voxmacs--spoken)))
           (voxmacs--run-next (make-list n (cdr voxmacs--spoken))))
          (command
           (setq voxmacs--repeated (cons command arg))
           (dotimes (_ n)
             (voxmacs-commands-call (lambda ()
                                      (let ((current-prefix-arg arg)
                                            (last-command-event (if (eq command 'self-insert-command) char last-command-event)))
                                        (setq this-command command)
                                        (call-interactively command))))))
          (t (user-error "nothing to repeat")))))

(voxmacs-define-command "repeat that" (&key count)
  "Run the last command once more, or COUNT more times."
  :history nil
  (voxmacs--repeat (or count 1)))

(voxmacs-define-command "again" ()
  "Run the last command once more."
  :history nil
  (voxmacs--repeat 1))

(voxmacs-define-command "twice" ()
  "Run the last command once more, making two."
  :history nil
  (voxmacs--repeat 1))

(voxmacs-define-command "times" (&key count)
  "Run the last command until it has run COUNT times."
  :history nil
  (voxmacs--repeat (1- count)))

(voxmacs-define-command "macro record" ()
  "Start recording a keyboard macro, as C-x (."
  :history nil
  (when defining-kbd-macro (user-error "already recording a macro"))
  (kmacro-start-macro nil))

(voxmacs-define-command "macro stop" ()
  "Stop recording the keyboard macro, as C-x )."
  :history nil
  (unless defining-kbd-macro (user-error "not recording a macro"))
  (kmacro-end-macro nil))

(voxmacs-define-command "macro play" (&key text)
  "Run the last keyboard macro, or the saved macro TEXT."
  :history nil
  (let ((macro (if text (cdr (assoc text voxmacs--macros)) last-kbd-macro)))
    (unless macro (user-error "no macro to play"))
    (voxmacs-commands-call (lambda ()
                             ;; A keyboard macro reads waiting events before its own.
                             (let ((waiting unread-command-events))
                               (setq unread-command-events nil)
                               (unwind-protect (execute-kbd-macro macro)
                                 (setq unread-command-events (append unread-command-events waiting))))))))

(voxmacs-define-command "macro save" (&key text)
  "Save the last keyboard macro under the name TEXT."
  :history nil
  (unless last-kbd-macro (user-error "no macro to save"))
  (setf (alist-get text voxmacs--macros nil nil #'equal) last-kbd-macro)
  (voxmacs-write-saved voxmacs-macros-file voxmacs--macros))

;;;; Typing and keys

(voxmacs-define-command "typed" (&key text)
  "Type the symbol's TEXT, such as \"=>\" for \"dub arrow\"."
  (voxmacs--type-command text))

(voxmacs-define-command "number" (&key text)
  "Type the digits TEXT."
  (voxmacs--type-command text))

(voxmacs-define-command "spell" (&key text)
  "Type the letters spelled."
  (voxmacs--type-command text))

(voxmacs-define-command "ship" (&key text)
  "Type the letters spelled, in capitals."
  (voxmacs--type-command (upcase text)))

(voxmacs-define-command "brief" (&key name)
  "Type the abbreviation spoken as NAME."
  (voxmacs--type-command (cdr (assoc name (append voxmacs-abbreviations voxmacs--abbreviations)))))

(voxmacs-define-command "date insert" ()
  "Type today's date, as 2026-01-31."
  (voxmacs--type-command (format-time-string "%F")))

(voxmacs-define-command "timestamp insert" ()
  "Type the date and time, as 2026-01-31 13:45:00."
  (voxmacs--type-command (format-time-string "%F %T")))

(voxmacs-define-command "padding" ()
  "Type two spaces, with point between them."
  (voxmacs--edit (lambda () (prog1 (list (voxmacs--type "  ")) (backward-char)))))

(voxmacs-define-command "pad" (&key keys)
  "Type a symbol with a space on each side, as \" + \" for \"pad plus\"."
  (voxmacs--type-command (format " %c " (voxmacs-grammar-letter-char (caar keys)))))

(voxmacs-define-command "pair" (&key name)
  "Type the paired delimiters NAME names, with point between them."
  (let ((d (voxmacs-scopes-delimiters name)))
    (voxmacs--edit (lambda ()
                     (prog1 (list (voxmacs--type (concat (car d) (cdr d))))
                       (backward-char (length (cdr d))))))))

;;;; Code

(defun voxmacs--code-command (typed)
  "Type TYPED, as `voxmacs-code-insert' takes it, as one voice command."
  (voxmacs--edit (lambda () (list (voxmacs-code-insert typed)))))

(voxmacs-define-command "math" (&key name)
  "Type an operator in the language at point, such as \" + \" for \"math
plus\" in Python."
  :cursorless '(nil "(Talon) op plus, heard where the language has the operator" "heard everywhere, refusing where the language has none of that name; Emacs Lisp gets a form, (+ )")
  (voxmacs--code-command (voxmacs-code-value :operators name)))

(voxmacs-define-command "is" (&key name)
  "Type a comparison in the language at point, such as \" == \" for \"is
equal\" in Python."
  (voxmacs--code-command (voxmacs-code-value :comparisons name)))

(voxmacs-define-command "put" (&key name)
  "Type a keyword in the language at point."
  :cursorless '(nil "(Talon) one or more keywords" "one keyword")
  (voxmacs--code-command (voxmacs-code-value :keywords name)))

(voxmacs-define-command "type" (&key name)
  "Type a type in the language at point."
  (voxmacs--code-command (voxmacs-code-value :types name)))

(voxmacs-define-command "returns" (&key name)
  "Type a function's return type in the language at point, such as
\" -> int\" in Python."
  (voxmacs--code-command (voxmacs-code-formatted :returns :types name)))

(voxmacs-define-command "is type" (&key name)
  "Type a type after a name in the language at point, such as \": int\"
in Python."
  (voxmacs--code-command (voxmacs-code-formatted :hint :types name)))

(voxmacs-define-command "cast to" (&key name)
  "Type a conversion to a type in the language at point, such as
\"(int)\" in C."
  (voxmacs--code-command (voxmacs-code-formatted :cast :types name)))

(voxmacs-define-command "phrase" (&key name)
  "Type what the words said alone type in the language at point, such
as \"self.\" for \"self dot\" in Python."
  :cursorless '(nil "(Talon) each language's own commands, as \"self taught\" and \"state if let some\"" "words of every language's table, said alone: \"self dot\", \"if let some\"")
  (voxmacs--code-command (voxmacs-code-value :phrases name)))

(voxmacs-define-command "funk" (&key name)
  "Type a call of a common function in the language at point, with point
in its arguments."
  (voxmacs--code-command (voxmacs-code-formatted :call :functions name)))

(voxmacs-define-command "dot" (&key name)
  "Type a call of a common method in the language at point, such as
\".append()\" in Python, with point in its arguments."
  (voxmacs--code-command (voxmacs-code-formatted :method :methods name)))

(voxmacs-define-command "import" (&key name)
  "Type an import of a common library in the language at point."
  (voxmacs--code-command (voxmacs-code-formatted :import :libraries name)))

(voxmacs-define-command "include" (&key name)
  "Type an import of a common library in the language at point, as
\"import\" does."
  (voxmacs--code-command (voxmacs-code-formatted :import :libraries name)))

(voxmacs-define-command "anno" (&key name)
  "Type a decorator, annotation or macro in the language at point, such
as \"@property\" in Python."
  :cursorless '(nil "(Talon) Rust's macros" "also Python's decorators and Java's annotations")
  (voxmacs--code-command (voxmacs-code-value :annotations name)))

(voxmacs-define-command "raise" (&key name)
  "Type the raising of an exception in the language at point, with point
in its arguments."
  :cursorless '(nil "(Talon) Python's" "every language with exceptions")
  (voxmacs--code-command (voxmacs-code-formatted :raise :exceptions name)))

(voxmacs-define-command "except" (&key name)
  "Type the catching of an exception in the language at point."
  :cursorless '(nil "(Talon) Python's" "every language with exceptions")
  (voxmacs--code-command (voxmacs-code-formatted :except :exceptions name)))

(voxmacs-define-command "funky" (&key text)
  "Start a function in the language at point, named by the dictated
TEXT in the language's naming convention, with point in its parameters."
  :cursorless '(nil "(Talon) takes modifiers, as \"pub funky\"" "no modifiers")
  (voxmacs--code-command (voxmacs-code-function text)))

(voxmacs-define-command "key" (&key keys)
  "Press KEYS, each a list of modifier words and a key word."
  (apply #'voxmacs-commands-next (mapcar #'voxmacs-commands-key keys)))

;;;; Emacs commands and prompts

(voxmacs-define-command "run" (&key name)
  "Run the Emacs command spoken as NAME, prompting as M-x does."
  (when (active-minibuffer-window) (user-error "finish the current prompt first"))
  (voxmacs-commands-prompt (voxmacs-commands-lookup name)))

(voxmacs-define-command "go ahead" ()
  "Confirm the current prompt."
  (unless (voxmacs-commands-press ?\r) (user-error "no prompt to confirm")))

(voxmacs-define-command "cancel" ()
  "Cancel the current prompt."
  (unless (voxmacs-commands-press ?\C-g) (user-error "no prompt to cancel")))

;;;; Dictation

(defcustom voxmacs-mixed-code-names nil
  "Whether mixed mode types speech that is not a command as a name in
code, written as the language's :naming says (snake_case in Python,
camelCase in JavaScript).  Speech in strings and comments stays prose.
A command heard wrongly is then typed as a name."
  :type 'boolean
  :group 'voxmacs)

(defun voxmacs--prose (words raw &optional formatter)
  "Type WORDS as prose, as dictation does, RAW when already formatted,
or as FORMATTER formats them."
  (voxmacs--edit (lambda ()
                   (let ((r (if formatter (voxmacs-dictate-insert formatter words) (voxmacs-dictate-prose words raw))))
                     (push (buffer-substring-no-properties (car r) (cdr r)) voxmacs--recent)
                     (voxmacs--trim 'voxmacs--recent)
                     (list r)))))

(defun voxmacs--naming ()
  "The formatter names take at point in mixed mode, or nil when speech
is typed as prose there, as in languages whose :naming is a prose
formatter (Markdown)."
  (when (and voxmacs-mixed-code-names (eq voxmacs-speech-mode 'mixed) (not (nth 8 (syntax-ppss))))
    (when-let* ((language (ignore-error user-error (voxmacs-code-language)))
                (naming (or (plist-get (cdr language) :naming) "snake")))
      (unless (voxmacs-dictate--prose-p naming) naming))))

(voxmacs-define-command "prose" (&key text)
  "Type TEXT as prose.  In code in mixed mode, type it as a name when
`voxmacs-mixed-code-names' says so."
  (let ((formatter (voxmacs--naming))
        (words (string-replace "'" "" (voxmacs-dictate-unformat text))))
    (if (and formatter (not (string-empty-p words)))
        (progn (setq voxmacs-dictate-next nil)
               (voxmacs--prose words nil formatter))
      (voxmacs--prose text nil))))

(voxmacs-define-command "dictate" (&key formatter text)
  "Type TEXT as FORMATTER formats it, or without TEXT the last kill
\(\"snake paste\"), its words unformatted unless FORMATTER is for prose."
  (let ((text (or text
                  (let ((kill (or (ignore-errors (current-kill 0 t)) (user-error "The kill ring is empty"))))
                    (if (voxmacs-dictate--prose-p formatter) kill (voxmacs-dictate-unformat kill))))))
    (voxmacs--edit (lambda () (list (voxmacs-dictate-insert formatter text))))))

(voxmacs-define-command "spell that" (&key formatter text)
  "Type the letters spelled, formatted when FORMATTER says how."
  (voxmacs--prose (if formatter (voxmacs-dictate-format formatter text) text) t))

(defun voxmacs--selected-text ()
  (unless (use-region-p) (user-error "nothing selected"))
  (buffer-substring-no-properties (region-beginning) (region-end)))

(voxmacs-define-command "format selection" (&key formatter)
  "Reformat the selection as FORMATTER says."
  (voxmacs--type-command (voxmacs-dictate-format formatter (voxmacs-dictate-unformat (voxmacs--selected-text)))))

(voxmacs-define-command "scratch selection" ()
  "Delete the selection."
  (voxmacs--selected-text)
  (voxmacs--type-command ""))

(voxmacs-define-command "select that" ()
  "Select what the last command acted on."
  (voxmacs--run-action "take" '(:modifiers nil :mark "that")))

(voxmacs-define-command "before that" ()
  "Put the cursor before what the last command acted on."
  :cursorless '(nil "(Talon) moves before the last phrase, in any mode" "in dictation mode; \"front that\" while awake")
  (voxmacs--run-action "front" '(:modifiers nil :mark "that")))

(voxmacs-define-command "capital" ()
  "Capitalize the next phrase."
  (setq voxmacs-dictate-next "cap"))

(voxmacs-define-command "no cap" ()
  "Take the capital off the next phrase."
  (setq voxmacs-dictate-next "no cap"))

(voxmacs-define-command "no space" ()
  "Join the next phrase to the text before it."
  (setq voxmacs-dictate-next "no space"))

(defun voxmacs--reformat (how)
  "Capitalize the last phrase, take its capital away, or join it to the
text before it, as HOW says."
  (pcase-let ((`(,beg . ,end) (car voxmacs--that)))
    (unless (and beg (marker-buffer beg)) (user-error "nothing to call that yet"))
    (with-current-buffer (marker-buffer beg)
      (voxmacs--edit
       (lambda ()
         (if (equal how "no space")
             (delete-region (save-excursion (goto-char beg) (skip-chars-backward " \t") (point)) beg)
           (save-excursion
             (goto-char beg)
             (when-let* ((c (and (< (point) end) (char-after))))
               (delete-char 1)
               (insert (if (equal how "cap") (upcase c) (downcase c))))))
         (list (cons beg end)))))))

(voxmacs-define-command "capital that" ()
  "Capitalize the last phrase."
  (voxmacs--reformat "cap"))

(voxmacs-define-command "no cap that" ()
  "Take the capital off the last phrase."
  (voxmacs--reformat "no cap"))

(voxmacs-define-command "no space that" ()
  "Join the last phrase to the text before it."
  (voxmacs--reformat "no space"))

(defun voxmacs--motion-target (direction n unit)
  "Where moving N UNITs (\"line\", \"word\" or \"char\") toward DIRECTION
from point ends."
  (save-excursion
    (pcase unit
      ("line" (let ((column (current-column)))
                (forward-line (if (equal direction "up") (- n) n))
                (move-to-column column)))
      ("word" (forward-word (if (equal direction "left") (- n) n)))
      ("char" (goto-char (max (point-min) (min (point-max) (+ (point) (if (equal direction "left") (- n) n)))))))
    (point)))

(defun voxmacs--unit (spoken)
  (cond ((string-prefix-p "line" spoken) "line")
        ((string-prefix-p "word" spoken) "word")
        (t "char")))

(voxmacs-define-command "go" (&key name count unit)
  "Move point COUNT units toward NAME, a direction."
  (deactivate-mark)
  (goto-char (voxmacs--motion-target name (or count 1) (voxmacs--unit unit))))

(voxmacs-define-command "go line start" ()
  "Move point to the start of the line."
  (deactivate-mark)
  (beginning-of-line))

(voxmacs-define-command "go line end" ()
  "Move point to the end of the line."
  (deactivate-mark)
  (end-of-line))

(voxmacs-define-command "select" (&key name count unit)
  "Extend the selection COUNT units toward NAME, a direction."
  (let ((target (voxmacs--motion-target name (or count 1) (voxmacs--unit unit))))
    (unless (use-region-p) (push-mark (point) t))
    (goto-char target)
    (activate-mark)
    (setq deactivate-mark nil)))

(voxmacs-define-command "clear" (&key name count unit)
  "Delete COUNT units toward NAME, a direction, and the selection, as
Talon extends the selection and then deletes."
  (let ((target (voxmacs--motion-target name (or count 1) (voxmacs--unit unit)))
        (from (if (use-region-p) (mark) (point))))
    (voxmacs--edit (lambda ()
                     (delete-region (min from target) (max from target))
                     (list (cons (point-marker) (point-marker)))))))

(defun voxmacs--recent-phrase (n)
  (or (nth (1- n) voxmacs--recent) (user-error "no phrase %d" n)))

(voxmacs-define-command "recent list" ()
  "Show the phrases dictated last, numbered."
  :cursorless '(nil "in a window" "in the echo area, the last ten")
  :history nil
  (unless voxmacs--recent (user-error "nothing dictated yet"))
  (message "voxmacs: %s" (string-join (seq-map-indexed (lambda (p i) (format "%d: %s" (1+ i) p))
                                                       (seq-take voxmacs--recent 10))
                                      "  ")))

(voxmacs-define-command "recent repeat" (&key count)
  "Type a recent phrase again: COUNT 1 is the newest."
  :history nil
  (voxmacs--prose (voxmacs--recent-phrase count) t))

(voxmacs-define-command "recent copy" (&key count)
  "Copy a recent phrase to the kill ring: COUNT 1 is the newest."
  :history nil
  (kill-new (voxmacs--recent-phrase count)))

(defun voxmacs--add-replacement (spoken)
  "Type the selection whenever SPOKEN, or what the selection says, is
dictated."
  (let ((written (voxmacs--selected-text)))
    (voxmacs-dictate-add-replacement (or spoken (voxmacs-dictate-unformat written)) written)))

(voxmacs-define-command "copy to vocabulary" (&key text)
  "Teach dictation the selected word, said as TEXT or as it reads."
  :cursorless '("copy to vocab" "teaches the recognizer the word" "types the word when you say it, as a replacement, since the dictation model can't learn words")
  (voxmacs--add-replacement text))

(voxmacs-define-command "copy to replacements" (&key text)
  "Type the selection whenever TEXT is dictated."
  (voxmacs--add-replacement text))

;;;; Windows and tabs

(defmacro voxmacs--window-errors (&rest body)
  "Run BODY, refusing with the message of any error it signals."
  `(condition-case err (progn ,@body)
     (error (user-error "%s" (error-message-string err)))))

(defun voxmacs-split-right ()
  "Split the selected window and select the new one on the right."
  (interactive)
  (select-window (split-window-right)))

(defun voxmacs-split-down ()
  "Split the selected window and select the new one below."
  (interactive)
  (select-window (split-window-below)))

(defun voxmacs-split-last ()
  "Select the previous window."
  (interactive)
  (other-window -1))

(defun voxmacs--resize-lines ()
  (if current-prefix-arg (prefix-numeric-value current-prefix-arg) voxmacs-split-resize-lines))

(defun voxmacs-split-grow (lines)
  "Make the selected window LINES taller, or wider when it is full height,
by `voxmacs-split-resize-lines' without a prefix argument."
  (interactive (list (voxmacs--resize-lines)))
  (enlarge-window lines (window-full-height-p)))

(defun voxmacs-split-shrink (lines)
  "Make the selected window LINES shorter, or narrower when it is full
height, by `voxmacs-split-resize-lines' without a prefix argument."
  (interactive (list (voxmacs--resize-lines)))
  (shrink-window lines (window-full-height-p)))

(defun voxmacs-split-widen (columns)
  "Make the selected window COLUMNS wider, by `voxmacs-split-resize-lines'
without a prefix argument."
  (interactive (list (voxmacs--resize-lines)))
  (enlarge-window columns t))

(defun voxmacs-split-narrow (columns)
  "Make the selected window COLUMNS narrower, by
`voxmacs-split-resize-lines' without a prefix argument."
  (interactive (list (voxmacs--resize-lines)))
  (shrink-window columns t))

(defun voxmacs-tab-final ()
  "Select the last tab."
  (interactive)
  (tab-bar-select-tab (length (funcall tab-bar-tabs-function))))

(defconst voxmacs--command-rows
  '(("split right" voxmacs-split-right) ("split down" voxmacs-split-down)
    ("split next" other-window) ("split last" voxmacs-split-last) ("split solo" delete-other-windows)
    ("split max" maximize-window) ("split rebalance" balance-windows)
    ("split clear" delete-window) ("split flip" window-swap-states)
    ("split grow" voxmacs-split-grow
     :cursorless ("split grow, split shrink, split widen, split narrow" "(Talon)" "five lines or columns, or as many as you say"))
    ("split shrink" voxmacs-split-shrink)
    ("split widen" voxmacs-split-widen) ("split narrow" voxmacs-split-narrow)
    ("tab next" tab-next) ("tab previous" tab-previous) ("tab close" tab-close) ("tab open" tab-new)
    ("tab restore" tab-undo) ("tab duplicate" tab-duplicate) ("go tab final" voxmacs-tab-final)
    ("mark" set-mark-command) ("go back" pop-to-mark-command) ("global go back" pop-global-mark)
    ("rectangle kill" kill-rectangle) ("rectangle copy" copy-rectangle-as-kill) ("rectangle yank" yank-rectangle)
    ("rectangle open" open-rectangle) ("rectangle clear" clear-rectangle) ("rectangle type" string-rectangle)
    ("rectangle mark" rectangle-mark-mode) ("rectangle number" rectangle-number-lines)
    ("term left" backward-sexp) ("term right" forward-sexp) ("term up" backward-up-list)
    ("term down" down-list) ("term kill" kill-sexp)
    ("transpose char" transpose-chars) ("transpose word" transpose-words) ("transpose line" transpose-lines)
    ("transpose term" transpose-sexps) ("transpose sentence" transpose-sentences)
    ("find next" voxmacs-search-next) ("find last" voxmacs-search-last) ("widen buffer" widen)
    ("tutorial resume" voxmacs-tutorial-resume) ("tutorial list" voxmacs-tutorial-list)
    ("command history" voxmacs-heard
     :cursorless (nil "(Talon) a list on screen" "the *voxmacs heard* buffer, with how each command went"))
    ("help voxmacs" voxmacs-help
     :cursorless (nil "help cursorless, a cheat sheet in the browser" "a help buffer of every action and command; \"help alphabet\", \"help symbols\", \"help formatters\", \"help scopes\", \"help keys\", \"help pairs\", \"help operators\", \"help reserved\" and \"help snip\" list those words, code words as typed in the language at point; M-x voxmacs-help-functions lists the common functions, methods and libraries"))
    ("help alphabet" voxmacs-help-alphabet) ("help symbols" voxmacs-help-symbols)
    ("help formatters" voxmacs-help-formatters) ("help scopes" voxmacs-help-scopes)
    ("help keys" voxmacs-help-keys) ("help pairs" voxmacs-help-pairs)
    ("help operators" voxmacs-help-operators) ("help reserved" voxmacs-help-keywords)
    ("help snip" voxmacs-help-snippets)
    ("debug start" voxmacs-debug-start
     :cursorless (nil "(Talon) the editor's debugger" "edebug on the function at point in Emacs Lisp, gdb elsewhere; remap voxmacs-debug-start for dape")))
  "The commands that call an Emacs command, as entries of
`voxmacs-custom-commands'.")

(voxmacs--register-command-rows 'command-rows voxmacs--command-rows)

(voxmacs-define-command "scroll up" (&key count)
  "Scroll the window back COUNT lines, or half a window."
  :cursorless '("scroll up, scroll down" "(Talon) scroll by the mouse wheel" "half a window, or as many lines as you say; \"page up\" and \"page down\" are keys")
  (voxmacs--window-errors (scroll-down (or count (/ (window-body-height) 2)))))

(voxmacs-define-command "scroll down" (&key count)
  "Scroll the window forward COUNT lines, or half a window."
  (voxmacs--window-errors (scroll-up (or count (/ (window-body-height) 2)))))

(voxmacs-define-command "prefix" (&key count)
  "Give the next command COUNT as its prefix argument, or C-u without one."
  :history nil
  (prefix-command-preserve-state)
  (setq prefix-arg (or count '(4))))

(voxmacs-define-command "go split" (&key count)
  "Select window number COUNT."
  (select-window (voxmacs-window count)))

(declare-function voxmacs-tutorial-step "voxmacs-tutorial" (n))

(voxmacs-define-command "tutorial" (&key count)
  "Go to the tutorial's step COUNT, opening the tutorial."
  :cursorless '("tutorial <number>, tutorial list" "starts one of several tutorials, or lists them" "goes to a step of the one tutorial, or lists the steps")
  (voxmacs-tutorial-step count))

(voxmacs-define-command "go tab" (&key count)
  "Select tab number COUNT."
  (unless (<= 1 count (length (funcall tab-bar-tabs-function)))
    (user-error "No tab %d" count))
  (tab-bar-select-tab count))

;;;; Lookups and search

(defun voxmacs--lisp-name (text)
  (string-join (split-string text) "-"))

(defun voxmacs--search-again (backward)
  "Find the newest search string again, BACKWARD or forward, from point,
wrapping around, and leave point after it, or before it backward."
  (let* ((string (or (car search-ring) (user-error "nothing searched yet")))
         (case-fold-search (isearch-no-upper-case-p string nil))
         (search (if backward #'search-backward #'search-forward))
         (start (point)))
    (unless (or (funcall search string nil t)
                (progn (goto-char (if backward (point-max) (point-min)))
                       (funcall search string nil t)))
      (goto-char start)
      (user-error "no %s" string))
    (unless (eq start (point)) (push-mark start t))))

(defun voxmacs-search-forward (string)
  "Search forward for STRING, wrapping around, as isearch would."
  (interactive (list (read-string "Search: ")))
  (isearch-update-ring string)
  (voxmacs--search-again nil))

(defun voxmacs-search-backward (string)
  "Search backward for STRING, wrapping around, as isearch would."
  (interactive (list (read-string "Search backward: ")))
  (isearch-update-ring string)
  (voxmacs--search-again t))

(defun voxmacs-search-next ()
  "Search forward for the last string searched."
  (interactive)
  (voxmacs--search-again nil))

(defun voxmacs-search-last ()
  "Search backward for the last string searched."
  (interactive)
  (voxmacs--search-again t))

(defconst voxmacs--lookup-rows
  '(("describe function" describe-function :text voxmacs--lisp-name
     :cursorless ("describe function, describe variable, describe symbol, customize face, manual"
                  "(Talon) types the name at the prompt" "show it at once when the name is exact"))
    ("describe variable" describe-variable :text voxmacs--lisp-name)
    ("describe symbol" describe-symbol :text voxmacs--lisp-name)
    ("customize face" customize-face :text voxmacs--lisp-name)
    ("apropos" apropos :text identity)
    ("manual" info-display-manual :text voxmacs--lisp-name)
    ("find" voxmacs-search-forward :text identity
     :cursorless ("find, find back, find next, find last" "(Talon) hunt this, hunt next"
                  "wrap around, as isearch does"))
    ("find back" voxmacs-search-backward :text identity)
    ("replace" query-replace :text identity
     :cursorless (nil "(Talon) replace this" "query-replace from the dictated text, asking for the replacement"))
    ("switch buffer" switch-to-buffer :text identity)
    ("occur" occur :text identity)
    ("help search" voxmacs-help-search :text identity))
  "The commands that take dictated text at their first prompt, as entries
of `voxmacs-custom-commands' with :text.")

(voxmacs--register-command-rows 'lookup-rows voxmacs--lookup-rows)

;;;; Custom commands

(defcustom voxmacs-custom-commands nil
  "Commands that call an Emacs command, as Talon's commands do: entries
\(SPOKEN COMMAND . OPTIONS).  \"SPOKEN\" calls COMMAND interactively, or
the command remapped in its place.  The option :edits t makes what the
command changes one voice command for \"scratch that\".  SPOKEN must not
already mean something.  For example, (\"save all\" save-some-buffers)."
  :type '(alist :key-type (string :tag "Spoken")
                :value-type (cons (function :tag "Command") (plist :tag "Options")))
  :group 'voxmacs
  :initialize #'custom-initialize-reset
  :set (lambda (symbol value)
         (set-default symbol value)
         (voxmacs-define-commands 'custom-commands value)))

;;;; Families

(voxmacs-define-family "merge" 'smerge-mode "smerge-")
(voxmacs-define-family "outline" 'outline-minor-mode "outline-")
(voxmacs-define-family "xref" 'xref--xref-buffer-mode "xref-")

(provide 'voxmacs-controls)
;;; voxmacs-controls.el ends here
