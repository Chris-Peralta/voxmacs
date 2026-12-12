;;; voxmacs-grammar.el --- Command grammar for voxmacs -*- lexical-binding: t -*-

;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:

;; Builds the vocabulary the helper is sent from the command set's
;; phony definitions, with its words and meanings.  A user's phony rule
;; is parsed with phony, from the words the helper gives it.  No buffer
;; access.

;;; Code:

(require 'json)
(require 'subr-x)
(require 'cl-lib)
(require 'voxmacs-phony)

(defgroup voxmacs nil "Voice editing." :group 'editing)

(defconst voxmacs-grammar--lisp-dir
  (file-name-directory (or load-file-name buffer-file-name)))

(defcustom voxmacs-wake-phrase nil
  "Wake phrase, or nil to use the vocabulary's."
  :type '(choice (const nil) string)
  :group 'voxmacs)

(defvar voxmacs-grammar--cache nil
  "List of `voxmacs-grammar--definitions', the vocabulary alist and its
meanings as the helper is sent them.")

(defun voxmacs-grammar--definitions ()
  "A value that is `equal' while the vocabulary's definitions, its
dictionaries' entries and the phony modules enabled stay the same."
  (list voxmacs-compat-definitions-tick (voxmacs-compat-enabled-modules)
        (voxmacs-compat-dictionaries-state)))

(defun voxmacs-grammar--build ()
  "Build the vocabulary again if a definition changed since."
  (unless (equal (car voxmacs-grammar--cache) (voxmacs-grammar--definitions))
    (let ((json (voxmacs-phony-vocabulary-json (voxmacs-phony-grammar))))
      (setq voxmacs-grammar--cache
            (list (voxmacs-grammar--definitions)
                  (json-parse-string json :object-type 'alist :array-type 'list)
                  ;; The roles are for the target reader alone.
                  (assq-delete-all 'roles (alist-get 'meanings (json-parse-string json :object-type 'alist))))))))

(defun voxmacs-grammar-vocabulary ()
  "The vocabulary of the phony definitions as an alist, shaped as
`json-parse-string' reads grammar/vocabulary.json, which is written
from the same definitions.  Built again when a definition changes."
  (voxmacs-grammar--build)
  (nth 1 voxmacs-grammar--cache))

(defun voxmacs-grammar--sent-meanings ()
  "The meanings the helper is sent, for `json-serialize'."
  (voxmacs-grammar--build)
  (nth 2 voxmacs-grammar--cache))

(defvar voxmacs-grammar--word-slots nil
  "Cons of the vocabulary and a table from each word of its slots to
their names.")

(defun voxmacs-grammar-word-slots (word)
  "The slots of the vocabulary file whose lists hold WORD, as symbols."
  (let ((vocab (voxmacs-grammar-vocabulary)))
    (unless (eq (car voxmacs-grammar--word-slots) vocab)
      (let ((table (make-hash-table :test #'equal)))
        (pcase-dolist (`(,slot . ,words) (alist-get 'slots vocab))
          (dolist (w words) (push slot (gethash w table))))
        (setq voxmacs-grammar--word-slots (cons vocab table))))
    (gethash word (cdr voxmacs-grammar--word-slots))))

(defun voxmacs-grammar--get (&rest path)
  (let ((v (voxmacs-grammar-vocabulary)))
    (dolist (k path v)
      (setq v (alist-get k v)))))

(defun voxmacs-grammar-wake-phrase ()
  (voxmacs-grammar-normalize (or voxmacs-wake-phrase (voxmacs-grammar--get 'wake 'phrase))))

(defvar voxmacs-grammar--runtime-slots nil
  "Alist of (NAME-STRING . WORDS) for slots filled at runtime, such as \"emacs\".")

(defvar voxmacs-grammar--runtime-tick 0
  "Incremented whenever a runtime slot changes.")

(defvar voxmacs-grammar-change-hook nil
  "Hook run after a runtime slot changes.")

(defun voxmacs-grammar-set-runtime-slot (name words)
  "Fill slot NAME (a string) with WORDS, overriding the vocabulary file."
  (setf (alist-get name voxmacs-grammar--runtime-slots nil nil #'equal) words)
  (setq voxmacs-grammar--runtime-tick (1+ voxmacs-grammar--runtime-tick))
  (run-hooks 'voxmacs-grammar-change-hook))

(defcustom voxmacs-spoken-forms nil
  "Alist of (ENTRY . SPOKEN): say SPOKEN for a word or phrase from the
vocabulary's word lists (letters, actions, commands, scopes, colors,
symbols...), as Cursorless's spoken form files.  Joining words such as
\"at\" and \"with\" keep their words.  For example, (\"air\" .
\"alpha\") makes the letter a \"alpha\", (\"start of\" . \"beginning
of\") renames the modifier and (\"scratch that\" . \"undo that\") the
command.  An entry in several lists is renamed in each.  Renaming leading
words renames them in every longer entry too: (\"split\" . \"window\")
makes \"split right\" \"window right\"."
  :type '(alist :key-type string :value-type string)
  :group 'voxmacs
  :initialize #'custom-initialize-default
  :set (lambda (symbol value)
         (set-default symbol value)
         (setq voxmacs-grammar--runtime-tick (1+ voxmacs-grammar--runtime-tick))
         (run-hooks 'voxmacs-grammar-change-hook)))

(defun voxmacs-grammar--spoken (entry)
  "How ENTRY, a word list entry, is said, after `voxmacs-spoken-forms'."
  (or (alist-get entry voxmacs-spoken-forms nil nil #'equal)
      (seq-some (pcase-lambda (`(,from . ,to))
                  (and (string-prefix-p (concat from " ") entry)
                       (concat to (substring entry (length from)))))
                voxmacs-spoken-forms)
      entry))

(defvar voxmacs-grammar--user-commands nil
  "Alist of (RULE . TEMPLATES): the user's phony rules said in the awake
vocabulary where they are interactive.")

(defvar voxmacs-grammar--user-rules nil
  "Alist of (NAME-STRING . ALTERNATIVES): the rules the user's rules use.")

(defvar voxmacs-grammar--user-slots nil
  "Alist of (NAME-STRING . WORDS): the dictionaries the user's rules say.")

(defvar voxmacs-grammar--user-marks nil
  "Alist of (TEMPLATE . MARK): the chain mark of each template of the
user's rules anchored by phony, \"start\", \"end\" or \"alone\".")

(defun voxmacs-grammar-set-user-commands (commands)
  "Say the user's phony rules COMMANDS, an alist of (RULE . EXPORT) as
`voxmacs-phony-user-rules' gives them, in the awake vocabulary, with the
words their dictionaries have now."
  (let* ((of (lambda (key) (delete-dups (mapcan (lambda (c) (copy-sequence (plist-get (cdr c) key))) commands))))
         (rules (funcall of :rules))
         (slots (mapcar (lambda (dictionary)
                          (cons (voxmacs-phony-user-slot dictionary)
                                (delete-dups (mapcar (lambda (entry) (voxmacs-grammar-normalize (car entry)))
                                                     (phony-dictionary-alist dictionary)))))
                        (funcall of :dictionaries)))
         (marks (mapcan (lambda (c)
                          (when-let* ((mark (pcase (plist-get (cdr c) :anchors)
                                              ('(t . t) "alone") ('(t . nil) "start") ('(nil . t) "end"))))
                            (mapcar (lambda (template) (cons template mark)) (plist-get (cdr c) :templates))))
                        commands))
         (commands (mapcar (lambda (c) (cons (car c) (plist-get (cdr c) :templates))) commands)))
    (unless (equal (list commands rules slots marks)
                   (list voxmacs-grammar--user-commands voxmacs-grammar--user-rules voxmacs-grammar--user-slots
                         voxmacs-grammar--user-marks))
      (setq voxmacs-grammar--user-commands commands
            voxmacs-grammar--user-rules rules
            voxmacs-grammar--user-slots slots
            voxmacs-grammar--user-marks marks
            voxmacs-grammar--runtime-tick (1+ voxmacs-grammar--runtime-tick))
      (run-hooks 'voxmacs-grammar-change-hook))))

(defun voxmacs-grammar-slots ()
  "Slots as an alist of (NAME-STRING . WORDS).  A copy has the words of
its original unless it was filled at runtime.  The dictionaries of the
user's rules follow."
  (let ((slots (mapcar (lambda (s)
                         (let ((name (symbol-name (car s))))
                           (cons name (cdr (or (assoc name voxmacs-grammar--runtime-slots) s)))))
                       (voxmacs-grammar--get 'slots))))
    (append slots
            (mapcar (pcase-lambda (`(,copy . ,original))
                      (let ((name (symbol-name copy)))
                        (cons name (cdr (or (assoc name voxmacs-grammar--runtime-slots)
                                            (assoc original slots))))))
                    (voxmacs-grammar--get 'copies))
            voxmacs-grammar--user-slots)))

(defun voxmacs-grammar-unset-runtime-slots (names)
  "Give the slots NAMES, strings, their words from the vocabulary file again."
  (setq voxmacs-grammar--runtime-slots
        (seq-remove (lambda (s) (member (car s) names)) voxmacs-grammar--runtime-slots)
        voxmacs-grammar--runtime-tick (1+ voxmacs-grammar--runtime-tick))
  (run-hooks 'voxmacs-grammar-change-hook))

(defun voxmacs-grammar--parts (vocabulary)
  "The vocabularies VOCABULARY is made of: its mix, or itself."
  (or (mapcar #'intern (alist-get vocabulary (voxmacs-grammar--get 'mixes)))
      (list vocabulary)))

(defun voxmacs-grammar-chained-p (vocabulary)
  "Whether an utterance in VOCABULARY may be several commands."
  (member (symbol-name vocabulary) (voxmacs-grammar--get 'chain 'vocabularies)))

(defun voxmacs-grammar-chain-ends ()
  "The templates that end a chain."
  (voxmacs-grammar--get 'chain 'ends))

(defun voxmacs-grammar-normalize (text)
  (string-join (split-string (downcase text)) " "))

;;;; Templates

(defun voxmacs-grammar--tokenize (template)
  "TEMPLATE's words, brackets, <slots> and {literals}, a literal's words
joined by single spaces."
  (let ((template (downcase template)) (start 0) tokens)
    (while (string-match "{\\([^}]*\\)}\\|[][]\\|[^][{} \t\n]+" template start)
      (setq start (match-end 0))
      (push (if (match-beginning 1)
                (concat "{" (voxmacs-grammar-normalize (match-string 1 template)) "}")
              (match-string 0 template))
            tokens))
    (nreverse tokens)))

(defun voxmacs-grammar--parse-seq (tokens)
  "Parse TOKENS into nodes.  Return (NODES . REST)."
  (let (nodes)
    (while (and tokens (not (equal (car tokens) "]")))
      (let ((tok (pop tokens)))
        (cond
         ((equal tok "[")
          (pcase-let ((`(,inner . ,rest) (voxmacs-grammar--parse-seq tokens)))
            (unless (equal (car rest) "]")
              (error "Unclosed [ in template"))
            (push (list :optional inner) nodes)
            (setq tokens (cdr rest))))
         ((string-match "\\`\\(.+\\)\\+\\'" tok)
          (push (list :repeat (car (car (voxmacs-grammar--parse-seq (list (match-string 1 tok)))))) nodes))
         ((string-match "\\`<\\(.+\\)>\\'" tok)
          (push (list :slot (match-string 1 tok)) nodes))
         ((string-match "\\`{\\(.+\\)}\\'" tok)
          (push (list :literal (match-string 1 tok)) nodes))
         (t (push (list :word tok) nodes)))))
    (cons (nreverse nodes) tokens)))

(defun voxmacs-grammar--parse-template (template)
  (pcase-let ((`(,nodes . ,rest) (voxmacs-grammar--parse-seq (voxmacs-grammar--tokenize template))))
    (when rest (error "Unexpected %S in template %S" (car rest) template))
    nodes))

(defun voxmacs-grammar-rules (vocabulary)
  "Rules of VOCABULARY as an alist of (NAME-STRING . ALTERNATIVES).  The
rules the user's rules use follow in the awake vocabulary."
  (let (rules)
    (dolist (part (voxmacs-grammar--parts vocabulary))
      (dolist (r (alist-get part (voxmacs-grammar--get 'rules)))
        (unless (assoc (symbol-name (car r)) rules)
          (push (cons (symbol-name (car r)) (cdr r)) rules))))
    (append (nreverse rules)
            (when (memq 'awake (voxmacs-grammar--parts vocabulary))
              voxmacs-grammar--user-rules))))

;;; Parsing user rules with phony

(defvar voxmacs-grammar--synced nil
  "The grammar `voxmacs-grammar--parse-grammar' last gave and what its
dictionaries were made from.")

(defun voxmacs-grammar--parse-grammar ()
  "The grammar a user's rule is parsed in, its vocabulary's dictionaries
holding the slots' words as said now.  The definitions keep theirs,
which the export reads."
  (voxmacs-grammar-vocabulary)
  (let* ((modules (voxmacs-phony-modules))
         (grammar (voxmacs-compat-grammar modules t))
         (key (and modules (list (car voxmacs-grammar--cache) voxmacs-grammar--runtime-tick
                                 voxmacs-spoken-forms (voxmacs-grammar-wake-phrase)))))
    ;; Without a command set there are no words of its to say.
    (unless (or (not modules)
                (and (eq grammar (car voxmacs-grammar--synced)) (equal key (cdr voxmacs-grammar--synced))))
      (cl-flet ((set (name alist)
                  (when (and (voxmacs-compat-defined-p name grammar)
                             (eq (voxmacs-compat-rule-type name grammar) 'dictionary))
                    (voxmacs-compat-set-dictionary name alist grammar))))
        (pcase-dolist (`(,name . ,entries) (voxmacs-grammar-slots))
          (set (voxmacs-phony-symbol name)
               (mapcar (lambda (entry)
                         (cons (voxmacs-grammar-normalize (voxmacs-grammar--spoken entry)) entry))
                       entries)))
        (let ((wake (voxmacs-grammar-wake-phrase)))
          (set (voxmacs-phony-symbol "wake") (list (cons wake wake))))
        (dolist (name (voxmacs-compat-rule-names grammar))
          (when-let* ((literal (plist-get (voxmacs-compat-rule-properties name grammar) :literal)))
            (set name (list (cons (voxmacs-grammar-normalize (voxmacs-grammar--spoken literal)) literal))))))
      (setq voxmacs-grammar--synced (cons grammar key)))
    grammar))

(defun voxmacs-grammar--modes (vocabulary grammar)
  "The modes under which phony parses VOCABULARY's rules in GRAMMAR: its
parts' and the versions of rules whose first part it has."
  (let ((parts (voxmacs-grammar--parts vocabulary)))
    (append
     (when (voxmacs-grammar-chained-p vocabulary) '(voxmacs-chain))
     (mapcar #'voxmacs-phony-part-mode parts)
     (seq-keep
      (lambda (name)
        (when (and (voxmacs-compat-defined-p name grammar) (eq (voxmacs-compat-rule-type name grammar) 'open))
          (let ((versions (voxmacs-compat-rule-alternatives name grammar)))
            (seq-some (lambda (part)
                        (car (memq (intern (format "%s@%s" name part)) versions)))
                      parts))))
      (voxmacs-compat-rule-names grammar)))))

(defun voxmacs-grammar-parse-user (rule words vocabulary)
  "The AST of WORDS, a string, said as the user's phony RULE in
VOCABULARY, and the grammar it is of, as (AST . GRAMMAR), or nil."
  (let* ((grammar (voxmacs-grammar--parse-grammar))
         (global-minor-modes (append (voxmacs-grammar--modes vocabulary grammar) global-minor-modes)))
    (when-let* ((ast (voxmacs-compat-parse-rule (split-string words) rule grammar #'downcase)))
      (cons ast grammar))))

(defun voxmacs-grammar-sayings (name)
  "How to say the action or command NAME: each template with a slot that
names it, with the slot's words for it, or with NAME as a {literal},
after `voxmacs-spoken-forms'."
  (let ((meanings (voxmacs-grammar--get 'meanings))
        (templates (delete-dups (mapcan (lambda (v) (copy-sequence (voxmacs-grammar--get 'templates v)))
                                        '(awake dictation))))
        ;; A target that takes text, as "seek <text>" does, is said as <target> is.
        (searches (mapcan (lambda (r) (unless (equal (cdr r) "") (list (car r))))
                          (alist-get 'targets (voxmacs-grammar--get 'meanings))))
        sayings)
    (pcase-dolist (`(,slot . ,words) (voxmacs-grammar-slots))
      (let* ((head (alist-get (intern slot) (alist-get 'commands meanings)))
             (said (cond ((equal head name) (format "<%s>" slot))
                         ((and (or (equal head "") (member slot (alist-get 'actions meanings)))
                               (member name words))
                          (voxmacs-grammar--spoken name)))))
        (dolist (template (and said templates))
          (when (and (string-search (format "<%s>" slot) template)
                     (voxmacs-grammar--names-p template slot meanings)
                     (not (seq-some (lambda (r) (string-search (format "<%s>" r) template)) searches)))
            (push (voxmacs-grammar--saying (string-replace (format "<%s>" slot) said template)) sayings)))))
    (dolist (template templates)
      (when (string-search (format "{%s}" name) template)
        (push (voxmacs-grammar--saying template) sayings)))
    (nreverse (delete-dups sayings))))

(defun voxmacs-grammar--names-p (template slot meanings)
  "Whether SLOT names the action or command in TEMPLATE, as the parser
reads it: the first action slot, or without one the first {literal} or
command slot.  \"{spell that} [<formatter>] <letters>\" is not named by
<formatter>, nor \"<pair> <wrap> <target>\" by <pair>."
  (let* ((actions (alist-get 'actions meanings))
         (in (lambda (slots text) (seq-some (lambda (s) (string-search (format "<%s>" s) text)) slots)))
         (before (substring template 0 (string-search (format "<%s>" slot) template))))
    (if (member slot actions)
        (not (funcall in actions before))
      (not (or (funcall in actions template)
               (string-search "{" before)
               (funcall in (mapcar (lambda (c) (symbol-name (car c))) (alist-get 'commands meanings)) before))))))

(defun voxmacs-grammar--said (template &optional braces)
  "TEMPLATE with each {literal} said as `voxmacs-spoken-forms' has it, in
BRACES when non-nil."
  (replace-regexp-in-string "{\\([^}]*\\)}"
                            (lambda (m)
                              (let ((spoken (voxmacs-grammar--spoken (substring m 1 -1))))
                                (if braces (concat "{" spoken "}") spoken)))
                            template t t))

(defun voxmacs-grammar--saying (template)
  "TEMPLATE as said, with each one-word slot that only joins, as
<pasted>, said as its word."
  (let ((meanings (voxmacs-grammar--get 'meanings)))
    (replace-regexp-in-string
     "<\\([^>]*\\)>"
     (lambda (m)
       (let* ((slot (substring m 1 -1))
              (words (cdr (assoc slot (voxmacs-grammar-slots)))))
         (if (and words (null (cdr words))
                  (not (assq (intern slot) (alist-get 'commands meanings)))
                  (not (member slot (alist-get 'actions meanings)))
                  (not (assq (intern slot) (alist-get 'fields meanings))))
             (voxmacs-grammar--spoken (car words))
           m)))
     (voxmacs-grammar--said template) t t)))

;;;; The grammar the helper hears

(defconst voxmacs-grammar-base-names
  '("digit" "digits" "letter" "number" "ordinal" "quantity" "quantityhundreds"
    "quantitythousands" "small" "teen" "tens" "unit" "wake" "zero")
  "The names of the helper's base vocabulary: a grammar refers to them
and never sends them.")

(defun voxmacs-grammar--used (texts rules)
  "The names TEXTS refer to as <name> or <name:capture>, directly or
through RULES, an alist of (NAME . ALTERNATIVES), but the base's and
the reserved ones."
  (let (used)
    (cl-labels ((visit (text)
                  (dolist (m (save-match-data
                               (let (found (start 0))
                                 (while (string-match "<\\([^>:]+\\)[^>]*>" text start)
                                   (push (match-string 1 text) found)
                                   (setq start (match-end 0)))
                                 (nreverse found))))
                    (unless (or (member m used) (member m '("text" "word")) (member m voxmacs-grammar-base-names))
                      (push m used)
                      (mapc #'visit (cdr (assoc m rules)))))))
      (mapc #'visit texts))
    (nreverse used)))

(defun voxmacs-grammar--entry (entry)
  "ENTRY of a word list as the grammar sends it: as said, standing for
ENTRY when said otherwise."
  (let ((spoken (voxmacs-grammar--spoken entry)))
    (if (equal spoken entry) entry `((words . ,spoken) (value . ,entry)))))

(defun voxmacs-grammar--user-active ()
  "The user's rules said, as `voxmacs-grammar--user-commands', that are
interactive in the current buffer."
  (let ((grammar (voxmacs-compat-grammar)))
    (seq-filter (lambda (c) (voxmacs-compat-rule-interactive-p (car c) grammar))
                voxmacs-grammar--user-commands)))

(defun voxmacs-grammar-protocol-key (vocabulary)
  "A value that is `equal' while what `voxmacs-grammar-protocol-vocabulary'
gives for VOCABULARY stays the same."
  (list vocabulary voxmacs-grammar--runtime-tick (voxmacs-grammar--definitions) voxmacs-spoken-forms))

(defun voxmacs-grammar--own-templates (vocabulary)
  "Templates of VOCABULARY's parts as written, without the user's."
  (mapcan (lambda (part) (copy-sequence (voxmacs-grammar--get 'templates part)))
          (voxmacs-grammar--parts vocabulary)))

(defun voxmacs-grammar--sent-templates (vocabulary)
  "Templates of VOCABULARY as written, each once, the user's first, so
a user's command wins a tie with voxmacs's on the same words.  Every
rule of the user's is sent, interactive here or not, so a buffer
switch builds nothing: `voxmacs-grammar-switched-off' says which are
off."
  (delete-dups (append (when (memq 'awake (voxmacs-grammar--parts vocabulary))
                         (mapcan (lambda (c) (copy-sequence (cdr c))) voxmacs-grammar--user-commands))
                       (voxmacs-grammar--own-templates vocabulary))))

(defun voxmacs-grammar-switched-off (vocabulary)
  "Ids of the templates of VOCABULARY's grammar switched off here, sorted:
those of the user's rules not interactive in the current buffer, but
for any an interactive rule or voxmacs says too."
  (when (and voxmacs-grammar--user-commands (memq 'awake (voxmacs-grammar--parts vocabulary)))
    (let* ((active (voxmacs-grammar--user-active))
           (on (append (mapcan (lambda (c) (copy-sequence (cdr c))) active)
                       (voxmacs-grammar--own-templates vocabulary))))
      (sort (delete-dups (seq-remove (lambda (tm) (member tm on))
                                     (mapcan (lambda (c) (copy-sequence (cdr c)))
                                             (seq-difference voxmacs-grammar--user-commands active))))
            #'string<))))

(defvar voxmacs-grammar--literals nil
  "Cons of what `voxmacs-grammar-literals' was made from and its value.")

(defun voxmacs-grammar-literals ()
  "Alist from each {literal} of the vocabulary renamed by
`voxmacs-spoken-forms', as said, to the literal."
  (let ((key (list (car voxmacs-grammar--cache) voxmacs-spoken-forms)))
    (unless (equal key (car voxmacs-grammar--literals))
      (let (literals)
        (dolist (text (append (seq-mapcat #'cdr (voxmacs-grammar--get 'templates))
                              (seq-mapcat #'cdr (seq-mapcat #'cdr (voxmacs-grammar--get 'rules)))))
          (dolist (token (voxmacs-grammar--tokenize text))
            (when (string-prefix-p "{" token)
              (let* ((literal (substring token 1 -1))
                     (said (voxmacs-grammar-normalize (voxmacs-grammar--spoken literal))))
                (unless (or (equal said literal) (assoc said literals))
                  (push (cons said literal) literals))))))
        (setq voxmacs-grammar--literals (cons key (nreverse literals)))))
    (cdr voxmacs-grammar--literals)))

(defun voxmacs-grammar-protocol-vocabulary (vocabulary)
  "The grammar the helper is sent for VOCABULARY.  Each template's id is
its text as written, and its text as said.  In a vocabulary that does
not chain every template is alone; in one that does, free words alone
and the drop phrase are, and the chain's ends end it."
  (let* ((templates (voxmacs-grammar--sent-templates vocabulary))
         (rules (voxmacs-grammar-rules vocabulary))
         (slots (voxmacs-grammar-slots))
         (used (voxmacs-grammar--used templates rules))
         (chained (voxmacs-grammar-chained-p vocabulary))
         (drop (voxmacs-grammar--get 'drop))
         (ends (voxmacs-grammar-chain-ends))
         (lists (seq-keep (lambda (name)
                            (when-let* ((slot (and (not (assoc name rules)) (assoc name slots))))
                              (cons (intern name) (vconcat (mapcar #'voxmacs-grammar--entry (cdr slot))))))
                          used))
         (sent-rules (seq-keep (lambda (name)
                                 (when-let* ((rule (assoc name rules)))
                                   (cons (intern name) (vconcat (mapcar (lambda (a) (voxmacs-grammar--said a t))
                                                                        (cdr rule))))))
                               used)))
    `((schema . 1)
      (extensions . ["meanings/1"])
      (templates . ,(vconcat
                     (mapcar (lambda (tm)
                               `((id . ,tm)
                                 (text . ,(voxmacs-grammar--said tm t))
                                 ,@(cond ((or (not chained) (equal tm "<text>") (equal tm drop))
                                          '((chain . "alone")))
                                         ((member tm ends) '((chain . "end")))
                                         ((assoc tm voxmacs-grammar--user-marks)
                                          `((chain . ,(cdr (assoc tm voxmacs-grammar--user-marks))))))))
                             templates)))
      ,@(when lists `((lists . ,lists)))
      ,@(when sent-rules `((rules . ,sent-rules)))
      (meanings . ,(append (voxmacs-grammar--sent-meanings)
                           (when-let* ((literals (voxmacs-grammar-literals)))
                             `((literals . ,(mapcar (pcase-lambda (`(,said . ,literal)) (cons (intern said) literal))
                                                    literals)))))))))

(defun voxmacs-grammar-base-change ()
  "The user's change to the helper's base vocabulary, as `setBase'
carries it, or nil: the wake phrase `voxmacs-wake-phrase' sets, and the
sleep words and the words of the base's lists `voxmacs-spoken-forms'
renames.  The drop phrase and the chain's words are not renamed."
  (let* ((words (append (ensure-list (voxmacs-grammar--get 'sleep))
                        (mapcan (lambda (slot)
                                  (and (member (car slot) voxmacs-grammar-base-names) (copy-sequence (cdr slot))))
                                (voxmacs-grammar-slots))))
         (rename (seq-keep (lambda (word)
                             (let ((spoken (voxmacs-grammar-normalize (voxmacs-grammar--spoken word))))
                               (unless (equal spoken word) (cons (intern word) spoken))))
                           (delete-dups words))))
    `(,@(when voxmacs-wake-phrase `((wake . ,(voxmacs-grammar-normalize voxmacs-wake-phrase))))
      ,@(when rename `((rename . ,rename))))))

;;;; The voxmacs engine

(defvar voxmacs-grammar--user-generations nil
  "Alist of the dictionaries the user's rules said last use and how many
times each had changed then.")

(defun voxmacs-grammar--generations (commands)
  "The dictionaries the user's COMMANDS use, as for
`voxmacs-grammar--user-generations'."
  (mapcar (lambda (dictionary) (cons dictionary (voxmacs-compat-dictionary-generation dictionary)))
          (delete-dups (mapcan (lambda (c) (copy-sequence (plist-get (cdr c) :dictionaries))) commands))))

(defun voxmacs-grammar--refresh-user (grammar)
  "Say the user's rules of GRAMMAR that voxmacs can say, where they are
interactive, and return all of them, as `voxmacs-phony-user-rules'."
  (let ((commands (voxmacs-phony-user-rules grammar)))
    (setq voxmacs-grammar--user-generations (voxmacs-grammar--generations commands))
    (voxmacs-grammar-set-user-commands
     (seq-filter (lambda (c) (plist-get (cdr c) :templates)) commands))
    commands))

(declare-function voxmacs-parse-user-warnings "voxmacs-parse")

(defun voxmacs-grammar-sync-user (grammar &optional warn)
  "Say the user's rules of GRAMMAR, the voxmacs engine's.  With WARN,
warn of those voxmacs leaves out or that take its words."
  (let ((commands (voxmacs-grammar--refresh-user grammar)))
    (when warn
      (dolist (message (voxmacs-parse-user-warnings grammar commands))
        (display-warning 'voxmacs message)))))

(defun voxmacs-grammar-sync-user-dictionaries (grammar)
  "Say the user's rules of GRAMMAR again if a dictionary they use changed."
  (unless (seq-every-p (pcase-lambda (`(,dictionary . ,generation))
                         (eql generation (voxmacs-compat-dictionary-generation dictionary)))
                       voxmacs-grammar--user-generations)
    (voxmacs-grammar--refresh-user grammar)))

(provide 'voxmacs-grammar)
;;; voxmacs-grammar.el ends here
