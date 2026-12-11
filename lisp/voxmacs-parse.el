;;; voxmacs-parse.el --- Commands the helper parses -*- lexical-binding: t -*-

;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:

;; The helper parses each phrase into commands: for each, the template
;; it matched, its parts and values, and the meanings the vocabulary
;; gives them.  This reads them into the plists the dispatch runs,
;; reading targets from the values by the vocabulary's roles.  Words
;; typed rather than heard are parsed by a helper of their own, started
;; with -parse-only, which loads no model and opens no microphone.  The
;; helper hears the sleep words and the wake phrase itself; a parse of
;; them is read as the commands that sleep and wake here.

;;; Code:

(require 'cl-lib)
(require 'json)
(require 'voxmacs-grammar)
(require 'voxmacs-phony)

;;;; Reading commands

(defun voxmacs-parse--literal (said)
  "The literal SAID stands for, as `voxmacs-spoken-forms' renames it."
  (or (cdr (assoc said (voxmacs-grammar-literals))) said))

(defun voxmacs-parse--value (ref value)
  "VALUE of a capture of the list or rule REF as the target reader reads
it: a rule's as its bindings, a base list's entry as the vocabulary's
word for it, however it was said, and any other as it is."
  (let ((table (pcase ref
                 ("letter" 'letters)
                 ("ordinal" 'ordinals)
                 ((or "zero" "unit" "teen" "tens" "digit") 'numbers))))
    (cond
     ((and (consp value) (assq 'alt value))
      (voxmacs-parse--bindings (alist-get 'parts value) (alist-get 'values value)))
     (table
      (let ((value (if (and (eq table 'numbers) (stringp value)) (string-to-number value) value)))
        (symbol-name (car (rassoc value (voxmacs-grammar--get table))))))
     (t value))))

(defun voxmacs-parse--bindings (parts values)
  "PARTS of a parse, with the captures' VALUES, as bindings in spoken
order: (REF . VALUE) for each capture of the list or rule REF, a rule's
VALUE its own bindings, and (\"{LITERAL}\" . LITERAL) for each literal,
a said optional's in its place."
  (mapcan (lambda (part)
            (let-alist part
              (cond
               (.literal (let ((literal (voxmacs-parse--literal .literal)))
                           (list (cons (format "{%s}" literal) literal))))
               ((eq .optional t) (voxmacs-parse--bindings .parts values))
               (.capture
                (list (cons .ref (voxmacs-parse--value .ref (alist-get (intern .capture) values))))))))
          parts))

(defun voxmacs-parse--captures (parts)
  "The captures of PARTS at their own level, a said optional's in its
place, as an alist from each capture's name to its part."
  (mapcan (lambda (part)
            (let-alist part
              (cond ((eq .optional t) (voxmacs-parse--captures .parts))
                    (.capture (list (cons .capture part))))))
          parts))

(defun voxmacs-parse--target (capture command)
  "The target plist the CAPTURE of COMMAND names: a list, a span, or text
searched for, as the vocabulary's targets say."
  (let-alist command
    (let* ((captures (voxmacs-parse--captures .parts))
           (ref (alist-get 'ref (cdr (assoc capture captures))))
           (value (voxmacs-parse--value ref (alist-get (intern capture) .values)))
           (takes (alist-get (intern ref) (voxmacs-grammar--get 'meanings 'targets))))
      (if (equal takes "")
          (voxmacs-grammar--target (cons ref value))
        (voxmacs-grammar--found
         value (seq-some (pcase-lambda (`(,name . ,part))
                           (and (equal (alist-get 'ref part) takes) (alist-get (intern name) .values)))
                         captures))))))

(defun voxmacs-parse--field (field capture command)
  "The value CAPTURE of COMMAND fills FIELD with, a keyword."
  (let-alist command
    (let ((ref (alist-get 'ref (cdr (assoc capture (voxmacs-parse--captures .parts))))))
      (voxmacs-grammar--value field (cons ref (voxmacs-parse--value ref (alist-get (intern capture) .values)))))))

(defun voxmacs-parse-command (said)
  "The command SAID, one of a parse's commands: ((words . WORDS) (command
. COMMAND)), as (WORDS . PLIST), PLIST nil when it means nothing.  A
user's phony rule is (:phony t :rule RULE :words WORDS), and a command
whose words cannot be read, as \"car special\", which names no
character, is (:refused t :message MESSAGE).  Otherwise COMMAND's
meanings say what it is.  An action is (:action A :modifiers MODS :color
C :letter L) for a hat, or (:action A :modifiers MODS :mark M) for
\"this\" or \"that\", where MODS apply from the last to the first (see
`voxmacs-grammar--modifier'); a range adds :range R :end TARGET, a list
is (:action A :items TARGETS), and text searched for is (:action A
:modifiers MODS :search TEXT), with :backward t for \"seek back\".  A
second target follows as :destination TARGET.  Anything else is
\(:command C), C the words that name it, such as \"scratch that\" or
\"scroll up\".  Either has the fields its other words fill, in the order
of `voxmacs-grammar--fields': (:command \"scroll up\" :count 3)."
  (let-alist said
    (cons .words
          (condition-case err
              (voxmacs-parse--meaning .words .command)
            (user-error (list :refused t :message (error-message-string err)))))))

(defun voxmacs-parse--meaning (words command)
  "The plist COMMAND, said as WORDS, is read as, as for `voxmacs-parse-command'."
  (let-alist command
    (cond
     ((when-let* ((rule (car (cl-rassoc-if (lambda (templates) (member .id templates))
                                           (voxmacs-grammar--user-active)))))
        (list :phony t :rule rule :words words)))
     ;; The helper's drop phrase is no grammar's.
     ((and (equal .id "drop") (not .grammar)) (list :command "cancel cancel"))
     (t
      (let ((fields (mapcan (lambda (key)
                              (when-let* ((capture (alist-get (intern (substring (symbol-name key) 1))
                                                              .meanings.fields)))
                                (list key (voxmacs-parse--field key capture command))))
                            voxmacs-grammar--fields))
            (targets (mapcar (lambda (capture) (voxmacs-parse--target capture command))
                             .meanings.targets)))
        (cond
         (.meanings.action
          (append (list :action .meanings.action)
                  ;; "drag up" alone drags the line at the cursor.
                  (or (car targets) '(:modifiers nil :mark "this"))
                  fields
                  (when (cdr targets) (list :destination (cadr targets)))))
         (.meanings.command (cons :command (cons .meanings.command fields)))))))))

(defun voxmacs-parse-lists (value)
  "VALUE, read from JSON with arrays as vectors, with them as lists."
  (cond ((vectorp value) (mapcar #'voxmacs-parse-lists value))
        ((consp value) (cons (voxmacs-parse-lists (car value)) (voxmacs-parse-lists (cdr value))))
        (t value)))

(defun voxmacs-parse-commands (said)
  "The commands SAID, a parse's, as `voxmacs-parse-command' reads each,
or nil when one of them means nothing."
  (let ((commands (mapcar #'voxmacs-parse-command said)))
    (unless (memq nil (mapcar #'cdr commands))
      commands)))

;;;; The parser

(defvar voxmacs-parse--connection nil
  "The helper that parses typed words, a `voxmacs-connection'.")

(defvar voxmacs-parse--sent nil
  "Alist from each vocabulary to (KEY OFF): the `voxmacs-grammar-protocol-key'
of the grammar last sent for it, or the grammar itself when it was
given, and the templates last switched off in it.")

(defvar voxmacs-parse--base nil
  "A list of the base change last sent, or nil before one is.")

(defvar voxmacs-parse-timeout 10
  "Seconds to wait for the parser's answer.")

(defvar voxmacs-parse-program nil
  "The program that parses typed words, or nil for `voxmacs-helper-program'.")

(defvar voxmacs-helper-program)
(declare-function voxmacs-connect "voxmacs-process")
(declare-function voxmacs-initialize-params "voxmacs-process")

(defun voxmacs-parse--program ()
  "The program that parses typed words, or nil when it is not installed."
  (let ((program (or voxmacs-parse-program voxmacs-helper-program)))
    (and program (file-executable-p program) program)))

(defun voxmacs-parse--refused (&optional why)
  (when voxmacs-parse--connection
    (ignore-errors (delete-process (jsonrpc--process voxmacs-parse--connection))))
  (setq voxmacs-parse--connection nil)
  (user-error "voxmacs: the helper could not parse typed words%s; if it is old, M-x voxmacs-install-helper updates it"
              (if why (format " (%s)" why) "")))

(defun voxmacs-parse--start ()
  "Start the parser if it is not running."
  (unless (and voxmacs-parse--connection (jsonrpc-running-p voxmacs-parse--connection))
    (let ((program (or (voxmacs-parse--program)
                       (user-error "voxmacs: the helper that parses typed words is not at %s; M-x voxmacs-install-helper downloads it"
                                   (or voxmacs-parse-program voxmacs-helper-program)))))
      (require 'voxmacs-process)
      (setq voxmacs-parse--sent nil
            voxmacs-parse--base nil
            voxmacs-parse--connection (voxmacs-connect "incant-parse" (list program "stdio" "-parse-only")))
      (let ((result (condition-case err
                        (jsonrpc-request voxmacs-parse--connection "initialize" (voxmacs-initialize-params)
                                         :timeout voxmacs-parse-timeout)
                      (jsonrpc-error (voxmacs-parse--refused (alist-get 'jsonrpc-error-message (cdr err)))))))
        (unless (eq (alist-get 'parseOnly (alist-get 'capabilities result)) t)
          (voxmacs-parse--refused "it is not a parser"))))))

(defun voxmacs-parse--send (method params)
  "Send METHOD with PARAMS, whose answer the next parse waits behind."
  (jsonrpc-async-request voxmacs-parse--connection method params
                         :success-fn #'ignore
                         :error-fn (lambda (err)
                                     ;; A refused grammar is sent again with the next parse.
                                     (setq voxmacs-parse--sent nil)
                                     (message "voxmacs: parser refused %s: %s" method (plist-get err :message)))
                         :timeout-fn #'ignore))

(defun voxmacs-parse--vocabulary (vocabulary &optional grammar)
  "Give the parser the base change and VOCABULARY's grammar, or GRAMMAR,
each if it changed since it was last sent.  A grammar is heard with the
base it was sent after, so a changed base sends each grammar again."
  (let ((base (voxmacs-grammar-base-change)))
    (unless (equal (list base) voxmacs-parse--base)
      (voxmacs-parse--send "setBase" `((change . ,(or base (make-hash-table)))))
      (setq voxmacs-parse--base (list base) voxmacs-parse--sent nil)))
  (unless (eq vocabulary 'asleep)
    (let ((key (or grammar (voxmacs-grammar-protocol-key vocabulary)))
          (off (unless grammar (voxmacs-grammar-switched-off vocabulary)))
          (sent (alist-get vocabulary voxmacs-parse--sent))
          (name (symbol-name vocabulary)))
      (unless (equal key (car sent))
        (voxmacs-parse--send "setGrammar" `((name . ,name)
                                            (grammar . ,(or grammar (voxmacs-grammar-protocol-vocabulary vocabulary))))))
      (unless (and sent (equal off (cadr sent)))
        (voxmacs-parse--send "updateGrammar" `((name . ,name) (off . ,(vconcat off)))))
      (setf (alist-get vocabulary voxmacs-parse--sent) (list key off)))))

(defun voxmacs-parse--state-command (id words)
  "The command the helper's state change ID, said as WORDS, runs here."
  `((words . ,words) (command (id . ,id) (meanings (command . ,(if (equal id "sleep") "sleep now" id))))))

(defun voxmacs-parse--answer (result text)
  "The commands RESULT, a parse's, says TEXT means, the sleep words and
the wake phrase as the commands that sleep and wake here, or nil."
  (let-alist result
    (let ((commands (voxmacs-parse-lists .commands)))
      (cond (.wake (list (voxmacs-parse--state-command "wake" (voxmacs-grammar-normalize text))))
            (.sleep (append commands
                            (list (voxmacs-parse--state-command
                                   "sleep" (voxmacs-grammar-normalize (voxmacs-grammar--spoken "sleep now"))))))
            (t commands)))))

(defun voxmacs-parse--ask (texts vocabulary &optional grammar)
  "The answers to parsing each of TEXTS in VOCABULARY, each the commands
of its parse as the helper sends them, or nil.  GRAMMAR, when given, is
VOCABULARY's.  In `asleep' only the wake phrase is heard."
  (when texts
    (voxmacs-parse--start)
    (voxmacs-parse--vocabulary vocabulary grammar)
    (let* ((answers (make-vector (length texts) 'unanswered))
           (conn voxmacs-parse--connection)
           (deadline (+ (float-time) voxmacs-parse-timeout)))
      (seq-do-indexed
       (lambda (text i)
         (jsonrpc-async-request conn "parse"
                                (if (eq vocabulary 'asleep)
                                    `((text . ,text) (asleep . t))
                                  `((text . ,text) (grammars . ,(vector (symbol-name vocabulary)))))
                                :success-fn (lambda (result) (aset answers i (voxmacs-parse--answer result text)))
                                :error-fn (lambda (err) (aset answers i (cons 'error (plist-get err :message))))
                                :timeout-fn #'ignore))
       texts)
      (while (and (eq (aref answers (1- (length answers))) 'unanswered)
                  (jsonrpc-running-p conn)
                  (< (float-time) deadline))
        (accept-process-output (jsonrpc--process conn) 0.05 nil t))
      (unless (jsonrpc-running-p conn) (voxmacs-parse--refused "it exited"))
      (mapcar (lambda (answer)
                (pcase answer
                  ('unanswered (error "voxmacs: the parser did not answer"))
                  (`(error . ,message) (error "voxmacs: the parser could not parse: %s" message))
                  (_ answer)))
              answers))))

(defun voxmacs-parse-said (text vocabulary)
  "The commands of TEXT, parsed by the helper in VOCABULARY, as it sends
them, or nil."
  (car (voxmacs-parse--ask (list text) vocabulary)))

(defun voxmacs-parse-chain (text vocabulary)
  "Parse TEXT as one or more commands in VOCABULARY, or return nil.
Return a list of (WORDS . COMMAND): each command's own words, and the
command as `voxmacs-parse-command' reads it."
  (voxmacs-parse-commands (voxmacs-parse-said text vocabulary)))

(defun voxmacs-parse (text vocabulary)
  "Parse TEXT as a complete command in VOCABULARY, or return nil.  The
command is as `voxmacs-parse-command' reads it; in a chain the commands
after the first follow as :then COMMANDS."
  (when-let* ((chain (voxmacs-parse-chain text vocabulary)))
    (append (cdar chain) (when (cdr chain) (list :then (mapcar #'cdr (cdr chain)))))))

;;;; Overlaps with the user's rules

;; A user's command that takes the same words as one of voxmacs's runs
;; instead of it (`voxmacs-grammar--parse-order').  The engine warns
;; of it, from sample phrases of each user template.

(defconst voxmacs-grammar--placeholder "xyzzy"
  "A word no vocabulary has, said for free words in sample phrases.")

(defconst voxmacs-grammar--most-samples 64
  "The most sample phrases of one template.")

(defconst voxmacs-grammar--overlap-checks 1024
  "The most sample phrases checked for overlaps, shared by the user's
commands, each checking at least 8.")

(defun voxmacs-grammar--samples (nodes rules slots memo)
  "Sample phrases of NODES, as word lists: each part's Nth for each N,
then each part's others in turn with the other parts' first.  RULES
and SLOTS are alists of alternatives' nodes and of words; MEMO, a hash
table, keeps each rule's samples."
  (let ((options (mapcar (lambda (node) (voxmacs-grammar--node-samples node rules slots memo)) nodes)))
    (when (seq-every-p #'identity options)
      (let ((firsts (mapcar #'car options)))
        (seq-take
         (delete-dups
          (append (cl-loop for n below (apply #'max (mapcar #'length options))
                           collect (mapcan (lambda (o) (copy-sequence (nth (% n (length o)) o))) options))
                  (cl-loop for others in options for i from 0
                           append (mapcar (lambda (o) (apply #'append (append (seq-take firsts i) (list o)
                                                                              (nthcdr (1+ i) firsts))))
                                          (cdr others)))))
         voxmacs-grammar--most-samples)))))

(defun voxmacs-grammar--node-samples (node rules slots memo)
  "Sample phrases of the template NODE, as for `voxmacs-grammar--samples'."
  (pcase node
    (`(:word ,word) (list (list word)))
    (`(:literal ,literal) (list (split-string (voxmacs-grammar--spoken literal))))
    (`(:optional ,inner) (cons nil (voxmacs-grammar--samples inner rules slots memo)))
    (`(:repeat ,inner) (voxmacs-grammar--node-samples inner rules slots memo))
    ((or '(:slot "text") '(:slot "word")) (list (list voxmacs-grammar--placeholder)))
    (`(:slot ,name)
     (if-let* ((alternatives (cdr (assoc name rules))))
         (with-memoization (gethash name memo)
           (seq-take (delete-dups (mapcan (lambda (a) (voxmacs-grammar--samples a rules slots memo)) alternatives))
                     voxmacs-grammar--most-samples))
       (mapcar (lambda (e) (split-string (voxmacs-grammar--spoken e))) (cdr (assoc name slots)))))))

(defun voxmacs-parse--own-grammar ()
  "voxmacs's own awake vocabulary, as the helper is sent it, without the
user's rules and the templates said alone."
  (let* ((voxmacs-grammar--user-commands nil)
         (grammar (copy-alist (voxmacs-grammar-protocol-vocabulary 'awake))))
    (setf (alist-get 'templates grammar)
          (vconcat (seq-remove (lambda (template) (equal (alist-get 'chain template) "alone"))
                               (alist-get 'templates grammar))))
    grammar))

(defun voxmacs-parse--own-commands (phrases)
  "For each of PHRASES, the command it is in voxmacs's own awake
vocabulary, as `voxmacs-parse-command' reads it, and how many of its
words are free, or nil when it is not one command."
  (mapcar (lambda (said)
            (when (and said (null (cdr said)))
              (when-let* ((command (cdr (voxmacs-parse-command (car said)))))
                (cons command
                      (let ((parts (alist-get 'parts (alist-get 'command (car said)))))
                        (length (split-string (or (seq-some (lambda (c) (and (member (alist-get 'ref (cdr c)) '("text" "word"))
                                                                             (alist-get 'words (cdr c))))
                                                            (voxmacs-parse--captures parts))
                                                  ""))))))))
          (voxmacs-parse--ask phrases 'voxmacs-own (voxmacs-parse--own-grammar))))

(defun voxmacs-parse-user-overlaps (commands)
  "For the user's rules COMMANDS, as `voxmacs-phony-user-rules' gives
them, a list of (RULE PHRASE NAME): a phrase of RULE that voxmacs says
as its action or command NAME."
  (let* ((own-rules (let ((voxmacs-grammar--user-rules nil)) (voxmacs-grammar-rules 'awake)))
         (own-slots (let ((voxmacs-grammar--user-slots nil)) (voxmacs-grammar-slots)))
         (memo (make-hash-table :test #'equal))
         (share (max 8 (/ voxmacs-grammar--overlap-checks (max 1 (length commands)))))
         (nodes (lambda (rules) (mapcar (lambda (r) (cons (car r) (mapcar #'voxmacs-grammar--parse-template (cdr r))))
                                        rules))))
    (let* ((samples (mapcar
                     (pcase-lambda (`(,rule . ,export))
                       (let ((rules (funcall nodes (append own-rules (plist-get export :rules))))
                             (slots (append own-slots
                                            (mapcar (lambda (d) (cons (voxmacs-phony-user-slot d)
                                                                      (mapcar #'car (phony-dictionary-alist d))))
                                                    (plist-get export :dictionaries)))))
                         (cons rule (seq-take (seq-mapcat (lambda (template)
                                                            (voxmacs-grammar--samples (voxmacs-grammar--parse-template template)
                                                                                      rules slots memo))
                                                          (plist-get export :templates))
                                              share))))
                     commands))
           (phrases (mapcar (lambda (words) (voxmacs-grammar-normalize (string-join words " ")))
                            (mapcan (lambda (s) (copy-sequence (cdr s))) samples)))
           (parsed (cl-mapcar #'cons phrases (voxmacs-parse--own-commands phrases))))
      (seq-keep
       (pcase-lambda (`(,rule . ,words-list))
         (let ((own (seq-take parsed (length words-list))))
           (setq parsed (nthcdr (length words-list) parsed))
           (cl-loop for words in words-list
                    for (phrase command . free) in own
                    ;; With more free words, voxmacs's parse loses.
                    when (and command (<= free (seq-count (lambda (w) (equal w voxmacs-grammar--placeholder)) words)))
                    return (list rule phrase (or (plist-get command :action) (plist-get command :command))))))
       samples))))

(defun voxmacs-parse-user-warnings (grammar &optional commands)
  "Warnings of the user's rules of GRAMMAR, COMMANDS as
`voxmacs-phony-user-rules' gives them: those voxmacs leaves out, and
those that take the words of a voxmacs command, which they then replace.
Overlaps are found by the helper, and left out until it is installed."
  (let ((commands (or commands (voxmacs-phony-user-rules grammar))))
    (append
     (voxmacs-phony-left-out grammar commands)
     (when (voxmacs-parse--program)
       (mapcar (pcase-lambda (`(,rule ,phrase ,name))
                 (format "`%s' takes the words of voxmacs's `%s', \"%s\", and runs instead of it" rule name phrase))
               (voxmacs-parse-user-overlaps
                (seq-filter (lambda (c) (plist-get (cdr c) :templates)) commands)))))))

(provide 'voxmacs-parse)
;;; voxmacs-parse.el ends here
