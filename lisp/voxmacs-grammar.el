;;; voxmacs-grammar.el --- Command grammar for voxmacs -*- lexical-binding: t -*-

;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:

;; Builds the vocabulary the helper is sent from the rules of
;; `voxmacs-vocabulary.el', with its words and meanings, and reads the
;; targets of the commands the helper parses by the vocabulary's roles.
;; A user's phony rule is parsed with phony, from the words the helper
;; gives it.  No buffer access.

;;; Code:

(require 'json)
(require 'subr-x)
(require 'cl-lib)
(require 'voxmacs-vocabulary)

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

;;;; Word values

;; The words of these tables are their slots' words (`voxmacs-define-slot'),
;; with a snapshot in the vocabulary file for measuring.

(defcustom voxmacs-symbols
  '(("dot" . ".") ("comma" . ",") ("semi" . ";") ("colon" . ":") ("question" . "?") ("bang" . "!")
    ("star" . "*") ("pound" . "#") ("percent" . "%") ("at sign" . "@") ("amper" . "&")
    ("minus" . "-") ("equals" . "=") ("plus" . "+") ("tilde" . "~") ("underscore" . "_")
    ("left paren" . "(") ("right paren" . ")") ("left square" . "[") ("right square" . "]")
    ("left brace" . "{") ("right brace" . "}") ("left angle" . "<") ("right angle" . ">")
    ("slash" . "/") ("backslash" . "\\") ("caret" . "^") ("pipe" . "|") ("quote" . "'")
    ("double quote" . "\"") ("grave" . "`") ("dollar" . "$"))
  "Symbol words and the characters they type and name hats by."
  :type '(alist :key-type string :value-type string)
  :group 'voxmacs)

(defcustom voxmacs-typed
  '(("new line" . "\n") ("double dash" . "--") ("triple quote" . "'''") ("triple grave" . "```")
    ("dot dot" . "..") ("ellipsis" . "...") ("comma and" . ", ") ("arrow" . "->")
    ("dub arrow" . "=>")
    ("dot pie" . ".py") ("dot see" . ".c") ("dot see sharp" . ".cs")
    ("dot c s s" . ".css") ("dot c s v" . ".csv") ("dot h t m l" . ".html")
    ("dot jason" . ".json") ("dot java" . ".java") ("dot java script" . ".js")
    ("dot type script" . ".ts") ("dot go lang" . ".go") ("dot mark down" . ".md")
    ("dot shell" . ".sh") ("dot text" . ".txt") ("dot toml" . ".toml")
    ("dot log" . ".log") ("dot s v g" . ".svg") ("dot tar" . ".tar"))
  "Words said alone that type text, and Talon's file extensions."
  :type '(alist :key-type string :value-type string)
  :group 'voxmacs)

(defcustom voxmacs-language-names
  '(("python" . "python") ("java script" . "js") ("type script" . "typescript") ("rust" . "rust")
    ("go lang" . "go") ("c plus plus" . "cpp") ("c sharp" . "csharp") ("c lang" . "c")
    ("java" . "java") ("ruby" . "ruby") ("lua" . "lua") ("bash" . "sh") ("c s s" . "css")
    ("h t m l" . "html") ("json" . "json") ("yaml" . "yaml") ("markdown" . "markdown")
    ("emacs lisp" . "elisp") ("kotlin" . "kotlin") ("p h p" . "php") ("scala" . "scala")
    ("elixir" . "elixir") ("r lang" . "r") ("s q l" . "sql"))
  "Language words, for \"force\" and code blocks, and the language names
Org source blocks use for them."
  :type '(alist :key-type string :value-type string)
  :group 'voxmacs)

(defconst voxmacs-grammar-plurals
  '(("full lines" . "full line") ("lines" . "line") ("short blocks" . "short block")
    ("blocks" . "block") ("code cells" . "code cell") ("chars" . "char")
    ("sub sub sections" . "sub sub section") ("sub sections" . "sub section")
    ("sub paragraphs" . "sub paragraph") ("subs" . "sub") ("tokens" . "token")
    ("sentences" . "sentence") ("files" . "file") ("links" . "link") ("left paints" . "left paint")
    ("right paints" . "right paint") ("short paints" . "short paint") ("paints" . "paint")
    ("instances" . "instance") ("strings" . "string") ("pairs" . "pair") ("rounds" . "round")
    ("boxes" . "box") ("curlies" . "curly") ("diamonds" . "diamond") ("quads" . "quad")
    ("twins" . "twin") ("skis" . "skis") ("escaped rounds" . "escaped round")
    ("escaped boxes" . "escaped box") ("escaped quads" . "escaped quad")
    ("escaped twins" . "escaped twin") ("sections" . "section") ("parts" . "part")
    ("chapters" . "chapter") ("paragraphs" . "paragraph") ("environments" . "environment")
    ("commands" . "command") ("elements" . "element") ("tags" . "tags")
    ("start tags" . "start tag") ("end tags" . "end tag") ("funk names" . "funk name")
    ("class names" . "class name") ("params" . "params") ("funks" . "funk") ("args" . "arg")
    ("statements" . "statement") ("classes" . "class") ("calls" . "call") ("comments" . "comment")
    ("lambdas" . "lambda") ("lists" . "list") ("maps" . "map") ("items" . "item") ("keys" . "key")
    ("values" . "value") ("names" . "name") ("types" . "type") ("conditions" . "condition")
    ("identifiers" . "identifier") ("invokes" . "invoke") ("branches" . "branch")
    ("if states" . "if state") ("regexes" . "regex") ("units" . "unit") ("selectors" . "selector")
    ("attributes" . "attribute"))
  "Plural scope words and the scopes they name.")

(defvar voxmacs-grammar-custom-plural-function #'ignore
  "Function from a word of the customplural slot to the scope it names.")

(defun voxmacs-grammar-letter-char (word)
  "Return the character that grapheme WORD (a letter, digit or symbol
word) names, or nil for \"special\"."
  (if-let* ((s (or (alist-get (intern word) (voxmacs-grammar--get 'letters))
                   (cdr (assoc word voxmacs-symbols)))))
      (string-to-char s)
    (when-let* ((n (alist-get (intern word) (voxmacs-grammar--get 'numbers))))
      (when (< n 10) (+ ?0 n)))))

(defun voxmacs-grammar-graphemes ()
  "Characters that have a grapheme word."
  (delq nil (mapcar #'voxmacs-grammar-letter-char
                    (append (voxmacs-grammar--get 'slots 'letter) (mapcar #'car voxmacs-symbols)
                            (voxmacs-grammar--get 'slots 'zero) (voxmacs-grammar--get 'slots 'unit)))))

(defun voxmacs-grammar-language (spoken)
  "The language name, as Org source blocks use, that SPOKEN names."
  (cdr (assoc spoken voxmacs-language-names)))

(defun voxmacs-grammar-colors ()
  (alist-get "color" (voxmacs-grammar-slots) nil nil #'equal))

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
  (let ((grammar (voxmacs-compat-grammar '(voxmacs) t))
        (key (list (car voxmacs-grammar--cache) voxmacs-grammar--runtime-tick
                   voxmacs-spoken-forms (voxmacs-grammar-wake-phrase))))
    (unless (and (eq grammar (car voxmacs-grammar--synced)) (equal key (cdr voxmacs-grammar--synced)))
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

;;;; Reading targets

(defun voxmacs-grammar--digits (binding)
  "The digits a small or number rule's BINDING says: \"twenty three\" is
\"23\", \"one two\" is \"12\", \"one hundred five\" is \"105\".  The
helper gives the value of either, which is read as it is."
  (let ((value (lambda (w) (alist-get (intern w) (voxmacs-grammar--get 'numbers))))
        (sub (cdr binding)))
    (cond
     ((atom sub) (format "%s" sub))
     ((equal (car binding) "small")
      (number-to-string (apply #'+ (mapcar (lambda (b) (funcall value (cdr b))) sub))))
     ((equal (caar sub) "unit")
      (number-to-string (+ (* 100 (funcall value (cdar sub)))
                           (if (cdr sub) (string-to-number (voxmacs-grammar--digits (cadr sub))) 0))))
     (t (mapconcat #'voxmacs-grammar--digits sub "")))))

(defun voxmacs-grammar--number (binding)
  (string-to-number (voxmacs-grammar--digits binding)))

(defconst voxmacs-grammar-roles
  '(("list" . "a target: one or more spans")
    ("span" . "a primitive target, or a range of two")
    ("primitive" . "one mark, hat, line, literal or scope, after its modifiers")
    ("connective" . "the words joining a range's two ends, such as \"past\"")
    ("modifiers" . "modifiers, applied from the last to the first")
    ("simple-modifier" . "a modifier its word names, such as \"inside\"")
    ("side" . "a side of a character, such as \"outside car x\"")
    ("character" . "a letter, digit or symbol word")
    ("scope" . "a scope its word names; with a character, a glyph scope")
    ("plural-scope" . "a scope its plural word names")
    ("custom-plural" . "a plural word `voxmacs-grammar-custom-plural-function' reads")
    ("ordinal-or-last" . "an end of an ordinal range")
    ("range" . "an ordinal range's connective")
    ("last" . "counts from the end")
    ("relative" . "the next or previous scope; \"previous\" counts back")
    ("direction" . "forward or backward from the target; \"backward\" counts back")
    ("every" . "makes each scope a target of its own")
    ("ancestor" . "the scope containing the one containing the target")
    ("literal-character" . "a character's text, searched for")
    ("literal-number" . "a number's digits, searched for")
    ("register" . "a register named by a letter")
    ("hat" . "a hat on a character")
    ("hat-color" . "a hat's color")
    ("hat-shape" . "a hat's shape")
    ("line" . "a line mark by its number: its word names the mark")
    ("mark" . "a mark its word names, such as \"this\"")
    ("backward" . "searches backward")
    ("keys" . "several keys, each a list of words")
    ("spelling" . "letters spelled, as their characters")
    ("typed" . "a word of `voxmacs-typed', as its text"))
  "The roles a vocabulary's meanings give its slots and rules, read by the
target reader, and what each means.  The reader names roles and the base
names (`letter', `number', `small', `unit', `ordinal'), never a slot or
rule of the vocabulary, so the vocabulary may rename or add one.")

(defvar voxmacs-grammar--target-roles nil
  "Cons of the vocabulary and its roles as a hash table.")

(defun voxmacs-grammar--role (name)
  "The role the vocabulary gives the slot or rule NAME, or nil."
  (let ((vocab (voxmacs-grammar-vocabulary)))
    (unless (eq (car voxmacs-grammar--target-roles) vocab)
      (let ((table (make-hash-table :test #'equal))
            (roles (alist-get 'roles (alist-get 'meanings vocab))))
        (pcase-dolist (`(,name . ,role) roles)
          (puthash (symbol-name name) role table))
        (setq voxmacs-grammar--target-roles (cons vocab table))))
    (gethash name (cdr voxmacs-grammar--target-roles))))

(defun voxmacs-grammar--with (role bindings)
  "The first of BINDINGS whose slot or rule has ROLE, or nil."
  (seq-find (lambda (b) (equal (voxmacs-grammar--role (car b)) role)) bindings))

(defun voxmacs-grammar--modifier (bindings)
  "Modifier plist from a modifier rule's BINDINGS: (:type TYPE :scope SCOPE),
with :index for an ordinal (negative from the end), :offset for a
relative scope (negative for \"previous\"), :index, :to and :range
for an ordinal range (\"first past third\"), :count for how many a
spoken number takes (type \"count\" from the target's own, negative
backward) and :every t to make them separate targets; or (:type WORD)
for a modifier such as \"inside\"."
  (let* ((get (lambda (role) (cdr (voxmacs-grammar--with role bindings))))
         (kind (funcall get "scope"))
         (glyph (when (equal (voxmacs-grammar--role (caar kind)) "character") (cdr (cadar kind)))))
    (cond
     ((funcall get "simple-modifier") (list :type (funcall get "simple-modifier")))
     ((funcall get "side") (list :type (funcall get "side") :char (cdar (funcall get "character"))))
     (t
      (let* ((scope (or (and glyph "glyph")
                        (cdar kind)
                        (pcase (car (funcall get "plural-scope"))
                          (`(,name . ,word)
                           (if (equal (voxmacs-grammar--role name) "custom-plural")
                               (funcall voxmacs-grammar-custom-plural-function word)
                             (cdr (assoc word voxmacs-grammar-plurals)))))))
             (ordinal (lambda (b) (alist-get (intern (or (cdr (assoc "ordinal" b)) "")) (voxmacs-grammar--get 'ordinals))))
             (n (funcall ordinal bindings))
             (last (lambda (b) (voxmacs-grammar--with "last" b)))
             (nth (lambda (b) (if (funcall last b) (- (or (funcall ordinal b) 1)) (funcall ordinal b))))
             (count (or (when-let* ((small (assoc "small" bindings))) (voxmacs-grammar--number small))
                        (when (funcall get "direction") 1)))
             (counted (when count (list :count count)))
             (every (and count (funcall get "every") '(:every t))))
        (append
         (cond
          ((funcall get "range")
           (let ((ends (seq-filter (lambda (b) (equal (voxmacs-grammar--role (car b)) "ordinal-or-last")) bindings)))
             (list :type "range" :scope scope :index (funcall nth (cdar ends))
                   :to (funcall nth (cdadr ends)) :range (funcall get "range"))))
          ((funcall get "relative")
           (append (list :type "relative" :scope scope
                         :offset (* (or n 1) (if (equal (funcall get "relative") "previous") -1 1)))
                   counted every))
          ((and (funcall last bindings) count)
           (append (list :type "ordinal" :scope scope :index (- count) :count count) every))
          ((funcall last bindings) (list :type "ordinal" :scope scope :index (- (or n 1))))
          (n (append (list :type "ordinal" :scope scope :index n) counted every))
          (count (append (list :type "count" :scope scope
                               :count (if (equal (funcall get "direction") "backward") (- count) count))
                         every))
          ((funcall get "every") (list :type "every" :scope scope))
          ((funcall get "ancestor") (list :type "grand" :scope scope))
          (t (list :type "containing" :scope scope)))
         (when glyph (list :char glyph))))))))

(defun voxmacs-grammar--modifiers (bindings)
  "The modifier plists of the modifiers among BINDINGS."
  (mapcar (lambda (m) (voxmacs-grammar--modifier (cdr m)))
          (cdr (voxmacs-grammar--with "modifiers" bindings))))

(defun voxmacs-grammar--primitive (bindings)
  "Target plist from a primitive rule's BINDINGS.  A hat adds :shape when
spoken, and a numbered window (\"this split two\") adds :window."
  (let ((get (lambda (role) (cdr (voxmacs-grammar--with role bindings))))
        (window (assoc "small" bindings)))
    (cons :modifiers
          (cons (voxmacs-grammar--modifiers bindings)
                (append
                 (cond
                 ((funcall get "literal-character")
                  (let ((word (cdar (funcall get "character"))))
                    (list :literal (string (or (voxmacs-grammar-letter-char word)
                                               (user-error "\"%s\" names no character" word))))))
                 ((funcall get "literal-number") (list :literal (voxmacs-grammar--digits (assoc "number" bindings))))
                 ((funcall get "register") (list :mark "register" :letter (cdr (assoc "letter" bindings))))
                 ((funcall get "hat")
                  (append (list :color (or (funcall get "hat-color") "default") :letter (cdar (funcall get "hat")))
                          (when-let* ((shape (funcall get "hat-shape"))) (list :shape shape))))
                 ((funcall get "line")
                  (let ((line (funcall get "line")))
                    (list :mark (cdar line) :number (voxmacs-grammar--number (cadr line)))))
                 (t (list :mark (or (funcall get "mark") "this"))))
                 (when window (list :window (voxmacs-grammar--number window))))))))

(defun voxmacs-grammar--span (bindings)
  "Target plist from a span rule's BINDINGS: a primitive, with :range
the connective's words (\"past\", \"slice until\") and :end the
primitive after them."
  (let* ((connective (lambda (b) (equal (voxmacs-grammar--role (car b)) "connective")))
         (ends (if (voxmacs-grammar--with "line" bindings)
                   (let ((start (voxmacs-grammar--primitive (seq-take-while (lambda (b) (not (funcall connective b)))
                                                                            bindings))))
                     (list start (list :modifiers nil :mark (plist-get start :mark)
                                       :number (voxmacs-grammar--number (assoc "number" bindings)))))
                 (mapcar (lambda (b) (voxmacs-grammar--primitive (cdr b)))
                         (seq-filter (lambda (b) (equal (voxmacs-grammar--role (car b)) "primitive")) bindings))))
         (range (when-let* ((words (cdr (seq-find connective bindings)))) (mapconcat #'cdr words " "))))
    (cond
     ((not range) (car ends))
     ((cdr ends) (append (car ends) (list :range range :end (cadr ends))))
     (t (list :modifiers nil :mark "this" :range range :end (car ends))))))

(defun voxmacs-grammar-target (bindings)
  "Target plist from a list's BINDINGS, as the rule `voxmacs-target'
gives them.  A list of several spans is (:items TARGETS)."
  (let ((items (mapcar (lambda (b) (voxmacs-grammar--span (cdr b)))
                       (seq-filter (lambda (b) (equal (voxmacs-grammar--role (car b)) "span")) bindings))))
    (if (cdr items) (list :items items) (car items))))

(defun voxmacs-grammar--target (binding)
  "Target plist from BINDING, a list or a span."
  (if (equal (voxmacs-grammar--role (car binding)) "span")
      (voxmacs-grammar--span (cdr binding))
    (voxmacs-grammar-target (cdr binding))))

(defun voxmacs-grammar--found (bindings text)
  "Target plist from a found rule's BINDINGS: TEXT searched for from the
cursor, backward when a binding has the backward role."
  (append (list :modifiers (voxmacs-grammar--modifiers bindings) :search text)
          (when (voxmacs-grammar--with "backward" bindings) (list :backward t))))

(defconst voxmacs-grammar--fields '(:position :name :snippet :formatter :text :language :count :keys :unit)
  "Command fields, in the order a parse lists them.")

(defun voxmacs-grammar--key-words (binding)
  "A key's modifier and key words, from its BINDING."
  (if (consp (cdr binding)) (mapcan #'voxmacs-grammar--key-words (cdr binding)) (list (cdr binding))))

(defun voxmacs-grammar--value (field binding)
  "What BINDING fills FIELD with: a number's count or digits, the letters
spelled, a typed symbol's text, keys, or the words themselves."
  (let ((name (car binding)))
    (pcase field
      (:count (voxmacs-grammar--number binding))
      (:keys (if (equal (voxmacs-grammar--role name) "keys")
                 (mapcar (lambda (k) (mapcan #'voxmacs-grammar--key-words (cdr k))) (cdr binding))
               (list (voxmacs-grammar--key-words binding))))
      ((guard (equal name "number")) (voxmacs-grammar--digits binding))
      ((guard (equal (voxmacs-grammar--role name) "spelling"))
       (mapconcat (lambda (l) (alist-get (intern (cdr l)) (voxmacs-grammar--get 'letters))) (cdr binding) ""))
      ((guard (equal (voxmacs-grammar--role name) "typed")) (cdr (assoc (cdr binding) voxmacs-typed)))
      (_ (cdr binding)))))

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
  (let* ((words (cons (voxmacs-grammar--get 'sleep)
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

;;;; phony-stdlib's interfaces

;; While voxmacs is phony's engine, `voxmacs--provide-stdlib' has
;; phony-stdlib's letter, digit, number and ordinal said with the
;; vocabulary's words.  A user's own provider still wins.

(with-eval-after-load 'phony-stdlib
  (phony-defun voxmacs-stdlib/letter ((word voxmacs-letter))
    :module voxmacs :interactive nil :provides letter
    (voxmacs-grammar-letter-char word))
  (phony-defun voxmacs-stdlib/digit ((word (| voxmacs-zero voxmacs-unit)))
    :module voxmacs :interactive nil :provides digit
    (alist-get (intern word) (voxmacs-grammar--get 'numbers)))
  (phony-defun voxmacs-stdlib/number ((bindings voxmacs-number))
    :module voxmacs :interactive nil :provides number
    (voxmacs-grammar--number (cons "number" bindings)))
  (phony-defun voxmacs-stdlib/ordinal ((word voxmacs-ordinal))
    :module voxmacs :interactive nil :provides ordinal
    (alist-get (intern word) (voxmacs-grammar--get 'ordinals))))

(provide 'voxmacs-grammar)
;;; voxmacs-grammar.el ends here
