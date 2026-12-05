;;; voxmacs-grammar.el --- Command grammar for voxmacs -*- lexical-binding: t -*-

;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:

;; Reads grammar/vocabulary.json, the single source of truth shared with
;; the Go helper, and parses command text into plists.  Pure: no buffer
;; access.

;;; Code:

(require 'json)
(require 'subr-x)
(require 'cl-lib)

(defconst voxmacs-grammar--lisp-dir
  (file-name-directory (or load-file-name buffer-file-name)))

(defcustom voxmacs-vocabulary-file
  ;; straight.el and elpaca copy it beside the Lisp files.
  (let ((flat (expand-file-name "vocabulary.json" voxmacs-grammar--lisp-dir)))
    (if (file-exists-p flat) flat
      (expand-file-name "../grammar/vocabulary.json" voxmacs-grammar--lisp-dir)))
  "Path to the vocabulary file."
  :type 'file
  :group 'voxmacs)

(defcustom voxmacs-wake-phrase nil
  "Wake phrase, or nil to use the one in `voxmacs-vocabulary-file'."
  :type '(choice (const nil) string)
  :group 'voxmacs)

(defvar voxmacs-grammar--cache nil
  "Cons of (FILE . MTIME) and the parsed vocabulary alist.")

(defun voxmacs-grammar-vocabulary ()
  "Return the vocabulary file as an alist, re-reading it when it changes."
  (let* ((file voxmacs-vocabulary-file)
         (key (cons file (file-attribute-modification-time (file-attributes file)))))
    (unless (equal (car voxmacs-grammar--cache) key)
      (setq voxmacs-grammar--cache
            (cons key (json-parse-string
                       (with-temp-buffer (insert-file-contents file) (buffer-string))
                       :object-type 'alist :array-type 'list))))
    (cdr voxmacs-grammar--cache)))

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

(defun voxmacs-grammar-slots ()
  "Slots as an alist of (NAME-STRING . WORDS).  A copy has the words of
its original unless it was filled at runtime."
  (let ((slots (mapcar (lambda (s)
                         (let ((name (symbol-name (car s))))
                           (cons name (cdr (or (assoc name voxmacs-grammar--runtime-slots) s)))))
                       (voxmacs-grammar--get 'slots))))
    (append slots
            (mapcar (pcase-lambda (`(,copy . ,original))
                      (let ((name (symbol-name copy)))
                        (cons name (cdr (or (assoc name voxmacs-grammar--runtime-slots)
                                            (assoc original slots))))))
                    (voxmacs-grammar--get 'copies)))))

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

(defun voxmacs-grammar-templates (vocabulary)
  "Templates of VOCABULARY (a symbol such as `awake'), with <wake> filled
in.  Commands, or a chain of them, may end with the drop phrase
\(\"cancel cancel\"), which throws the utterance away."
  (let ((wake (voxmacs-grammar-wake-phrase))
        (drop (voxmacs-grammar--get 'drop)))
    (mapcar (lambda (tm)
              (string-replace "<wake>" wake
                              (if (or (not drop) (voxmacs-grammar-chained-p vocabulary)
                                      (equal tm drop) (string-search "<wake>" tm)
                                      (string-search "<text>" tm))
                                  tm
                                (format "%s [%s]" tm drop))))
            (delete-dups (mapcan (lambda (part) (copy-sequence (voxmacs-grammar--get 'templates part)))
                                 (voxmacs-grammar--parts vocabulary))))))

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
  "Rules of VOCABULARY as an alist of (NAME-STRING . ALTERNATIVES)."
  (let (rules)
    (dolist (part (voxmacs-grammar--parts vocabulary) (nreverse rules))
      (dolist (r (alist-get part (voxmacs-grammar--get 'rules)))
        (unless (assoc (symbol-name (car r)) rules)
          (push (cons (symbol-name (car r)) (cdr r)) rules))))))

(defun voxmacs-grammar--first (nodes rules slots)
  "(WORDS . NULLABLE) for NODES: the words a match can start with, or
`any', and whether NODES can match nothing."
  (let (words (nullable t))
    (while (and nodes nullable (not (eq words 'any)))
      (pcase-let ((`(,w . ,n)
                   (pcase (car nodes)
                     (`(:word ,w) (cons (list w) nil))
                     (`(:literal ,l) (cons (list (car (split-string (voxmacs-grammar--spoken l)))) nil))
                     ('(:slot "text") (cons 'any nil))
                     (`(:optional ,inner) (cons (car (voxmacs-grammar--first inner rules slots)) t))
                     (`(:slot ,name)
                      (if-let* ((alts (cdr (assoc name rules))))
                          (let (ws n)
                            (dolist (alt alts (cons ws n))
                              (pcase-let ((`(,aw . ,an) (voxmacs-grammar--first alt rules slots)))
                                (setq ws (if (or (eq ws 'any) (eq aw 'any)) 'any (append aw ws))
                                      n (or n an)))))
                        (cons (mapcar #'caar (cdr (assoc name slots))) nil))))))
        (setq words (if (or (eq words 'any) (eq w 'any)) 'any (append w words))
              nullable n
              nodes (cdr nodes))))
    (cons words nullable)))

(defun voxmacs-grammar--starter (nodes rules slots)
  "A predicate on the next word, nil when NODES may start with any word
or none."
  (pcase-let ((`(,words . ,nullable) (voxmacs-grammar--first nodes rules slots)))
    (unless (or nullable (eq words 'any))
      (let ((set (make-hash-table :test #'equal)))
        (dolist (w words) (puthash w t set))
        set))))

(defun voxmacs-grammar--compile (vocabulary)
  "Parsed templates, rules and slots of VOCABULARY, as a plist.  Rule
alternatives are (STARTER . NODES), STARTER a set of the words they can
start with or nil for any; slots are tables from an entry's first
spoken word to its entries, each (SPOKEN-WORDS . ENTRY)."
  (let* ((slots (mapcar (lambda (s)
                          (cons (car s) (mapcar (lambda (e) (cons (split-string (voxmacs-grammar--spoken e)) e))
                                                (cdr s))))
                        (voxmacs-grammar-slots)))
         (rules (mapcar (lambda (r) (cons (car r) (mapcar #'voxmacs-grammar--parse-template (cdr r))))
                        (voxmacs-grammar-rules vocabulary)))
         (templates (mapcar (lambda (tm) (cons tm (voxmacs-grammar--parse-template tm)))
                            (voxmacs-grammar-templates vocabulary))))
    (list :templates (mapcar #'cdr templates)
          :chain (voxmacs-grammar--chain-roles vocabulary templates rules slots)
          :ender (and (voxmacs-grammar-chained-p vocabulary) (voxmacs-grammar--get 'chain 'ender))
          :rules (mapcar (lambda (r)
                           (cons (car r) (mapcar (lambda (alt) (cons (voxmacs-grammar--starter alt rules slots) alt))
                                                 (cdr r))))
                         rules)
          :slots (mapcar (lambda (s)
                           (let ((index (make-hash-table :test #'equal)))
                             (dolist (entry (reverse (cdr s)))
                               (when (car entry) (push entry (gethash (caar entry) index))))
                             (cons (car s) index)))
                         slots))))

(defun voxmacs-grammar--min-words (nodes rules slots memo)
  "The length of the shortest phrase of NODES, or nil when there is none.
MEMO, a hash table, keeps the length for each rule and slot."
  (catch 'none
    (let ((n 0))
      (dolist (node nodes n)
        (setq n (+ n (pcase node
                       (`(:word ,_) 1)
                       (`(:literal ,l) (length (split-string (voxmacs-grammar--spoken l))))
                       (`(:optional ,_) 0)
                       ('(:slot "text") 1)
                       (`(:slot ,name)
                        (or (voxmacs-grammar--min-words-of name rules slots memo) (throw 'none nil))))))))))

(defun voxmacs-grammar--min-words-of (name rules slots memo)
  "The length of the shortest phrase of the rule or slot NAME, or nil."
  (pcase (gethash name memo 'unknown)
    ('unknown
     (let ((lengths (if-let* ((alts (cdr (assoc name rules))))
                        (delq nil (mapcar (lambda (a) (voxmacs-grammar--min-words a rules slots memo)) alts))
                      (delq 0 (mapcar (lambda (e) (length (car e))) (cdr (assoc name slots)))))))
       (puthash name (and lengths (apply #'min lengths)) memo)))
    (n n)))

(defun voxmacs-grammar--chain-roles (vocabulary templates rules slots)
  "For a chained VOCABULARY, the role of each of TEMPLATES, given as
\(TEXT . NODES): `alone' for the whole utterance, `end' for one that
ends a chain, `link' for one another command may follow, `short' for one
that can be one word and so joins only through the separator, or
`short-end'."
  (when (voxmacs-grammar-chained-p vocabulary)
    (let ((ends (voxmacs-grammar--get 'chain 'ends))
          (drop (voxmacs-grammar--get 'drop))
          (memo (make-hash-table :test #'equal)))
      (mapcar (pcase-lambda (`(,tm . ,nodes))
                (let ((short (eql 1 (voxmacs-grammar--min-words nodes rules slots memo)))
                      (end (or (member tm ends) (equal (car (last nodes)) '(:slot "text")))))
                  (cond ((member tm (list "<text>" drop)) 'alone)
                        (short (if end 'short-end 'short))
                        (end 'end)
                        (t 'link))))
              templates))))

(defvar voxmacs-grammar--compiled-cache nil)

(defun voxmacs-grammar--compiled (vocabulary)
  (voxmacs-grammar-vocabulary)
  (let ((key (list (car voxmacs-grammar--cache) vocabulary (voxmacs-grammar-wake-phrase)
                   voxmacs-grammar--runtime-tick voxmacs-spoken-forms)))
    (or (cdr (assoc key voxmacs-grammar--compiled-cache))
        (let ((g (voxmacs-grammar--compile vocabulary)))
          (setq voxmacs-grammar--compiled-cache
                (cons (cons key g) (seq-take voxmacs-grammar--compiled-cache 7)))
          g))))

(defun voxmacs-grammar--match (g nodes words bindings k)
  "Call K with (REST BINDINGS) for every way NODES match a prefix of WORDS.
BINDINGS are newest first; a rule binds (NAME . SUB-BINDINGS) in order.
Free words take the rest of WORDS, or stop before G's ender when words
follow it."
  (if (null nodes)
      (funcall k words bindings)
    (let ((next (lambda (rest bs) (voxmacs-grammar--match g (cdr nodes) rest bs k))))
      (pcase (car nodes)
        (`(:optional ,inner)
         (voxmacs-grammar--match g inner words bindings next)
         (funcall next words bindings))
        ('(:slot "text")
         (when words
           (funcall k nil (cons (cons "text" (string-join words " ")) bindings))
           (when-let* ((ender (plist-get g :ender)))
             (cl-loop for tail on (cdr words) for i from 1
                      when (and (equal (car tail) ender) (cdr tail))
                      do (funcall k tail (cons (cons "text" (string-join (take i words) " ")) bindings))))))
        (`(:slot ,name)
         (if-let* ((alts (cdr (assoc name (plist-get g :rules)))))
             (pcase-dolist (`(,starter . ,alt) alts)
               (when (or (not starter) (and words (gethash (car words) starter)))
                 (voxmacs-grammar--match
                  g alt words nil
                  (lambda (rest sub) (funcall next rest (cons (cons name (reverse sub)) bindings))))))
           (when-let* ((index (cdr (assoc name (plist-get g :slots)))))
             (pcase-dolist (`(,spoken . ,entry) (and words (gethash (car words) index)))
               (let ((n (length spoken)))
                 (when (equal (seq-take words n) spoken)
                   (funcall next (nthcdr n words) (cons (cons name entry) bindings))))))))
        (`(:word ,w)
         (when (equal (car words) w)
           (funcall next (cdr words) bindings)))
        (`(:literal ,l)
         (let* ((spoken (split-string (voxmacs-grammar--spoken l)))
                (n (length spoken)))
           (when (equal (seq-take words n) spoken)
             (funcall next (nthcdr n words) (cons (cons (concat "{" l "}") l) bindings)))))))))

(defun voxmacs-grammar--free (bindings)
  "How many free words end BINDINGS, newest first."
  (if (equal (caar bindings) "text") (length (split-string (cdar bindings))) 0))

(defun voxmacs-grammar--better (p q)
  "Whether parse P beats Q: fewer free words, then fewer commands.  A
parse is (FREE . COMMANDS), COMMANDS each (BINDINGS . WORDS), or nil."
  (and p (or (null q) (< (car p) (car q))
             (and (= (car p) (car q)) (< (length (cdr p)) (length (cdr q)))))))

(defun voxmacs-grammar--chained (g words joined memo)
  "The best parse of WORDS as one or more commands of G, the first not
short when JOINED (it follows a command without the separator).  The
ender after a command's free words starts the next, as if JOINED."
  (let ((key (cons (length words) joined)))
    (if-let* ((hit (assoc key (car memo))))
        (cdr hit)
      (let ((sep (voxmacs-grammar--get 'chain 'separator)) best)
        (cl-loop
         for tm in (plist-get g :templates) for role in (plist-get g :chain)
         unless (or (eq role 'alone) (and joined (memq role '(short short-end))))
         do (voxmacs-grammar--match
             g tm words nil
             (lambda (rest bs)
               (unless (eq rest words)
                 (let ((this (cons (reverse bs) (take (- (length words) (length rest)) words)))
                       candidates)
                   (cond ((null rest) (push (list 0) candidates))
                         ((equal (car (last tm)) '(:slot "text"))
                          (when (equal (car rest) (plist-get g :ender))
                            (push (voxmacs-grammar--chained g (cdr rest) t memo) candidates)))
                         ((memq role '(end short-end)))
                         (t (when (eq role 'link)
                              (push (voxmacs-grammar--chained g rest t memo) candidates))
                            (when (and (equal (car rest) sep) (cdr rest))
                              (push (voxmacs-grammar--chained g (cdr rest) nil memo) candidates))))
                   (dolist (after candidates)
                     (when-let* ((p (and after (cons (+ (car after) (voxmacs-grammar--free bs))
                                                     (cons this (cdr after))))))
                       (when (voxmacs-grammar--better p best) (setq best p)))))))))
        (push (cons key best) (car memo))
        best))))

(defun voxmacs-grammar--commands (text vocabulary)
  "The best full parse of TEXT: a list of commands, each (BINDINGS
. WORDS), bindings in order, or nil.  A parse without free words beats
one with them, then the one with the fewest free words, then the one
with the fewest commands."
  (let* ((g (voxmacs-grammar--compiled vocabulary))
         (words (split-string text))
         (drop (split-string (or (voxmacs-grammar--get 'drop) "")))
         best)
    (cl-loop
     with roles = (plist-get g :chain)
     for tm in (plist-get g :templates)
     for role = (pop roles)
     when (or (not (plist-get g :chain)) (eq role 'alone))
     do (voxmacs-grammar--match
         g tm words nil
         (lambda (rest bs)
           (let ((p (cons (voxmacs-grammar--free bs) (list (cons (reverse bs) words)))))
             (when (and (null rest) (voxmacs-grammar--better p best))
               (setq best p)))))
     until (eql (car best) 0))
    (when (plist-get g :chain)
      (let ((p (voxmacs-grammar--chained g words nil (list nil))))
        (when (voxmacs-grammar--better p best) (setq best p)))
      (when (and drop (> (length words) (length drop)) (equal (last words (length drop)) drop))
        (let ((p (voxmacs-grammar--chained g (butlast words (length drop)) nil (list nil))))
          (when (and p (= (voxmacs-grammar--free (reverse (caar (last (cdr p))))) 0)
                     (voxmacs-grammar--better p best))
            (setq best p)))))
    (cdr best)))

;;;; Parsing

(defun voxmacs-grammar--digits (binding)
  "The digits a small or number rule's BINDING says: \"twenty three\" is
\"23\", \"one two\" is \"12\", \"one hundred five\" is \"105\"."
  (let ((value (lambda (w) (alist-get (intern w) (voxmacs-grammar--get 'numbers))))
        (sub (cdr binding)))
    (cond
     ((equal (car binding) "small")
      (number-to-string (apply #'+ (mapcar (lambda (b) (funcall value (cdr b))) sub))))
     ((equal (caar sub) "unit")
      (number-to-string (+ (* 100 (funcall value (cdar sub)))
                           (if (cdr sub) (string-to-number (voxmacs-grammar--digits (cadr sub))) 0))))
     (t (mapconcat #'voxmacs-grammar--digits sub "")))))

(defun voxmacs-grammar--number (binding)
  (string-to-number (voxmacs-grammar--digits binding)))

(defun voxmacs-grammar--modifier (bindings)
  "Modifier plist from a mod rule's BINDINGS: (:type TYPE :scope SCOPE),
with :index for an ordinal (negative from the end), :offset for a
relative scope (negative for \"previous\"), :index, :to and :range
for an ordinal range (\"first past third\"), :count for how many a
spoken number takes (type \"count\" from the target's own, negative
backward) and :every t to make them separate targets; or (:type WORD)
for a modifier such as \"inside\"."
  (let ((get (lambda (k) (cdr (assoc k bindings)))))
    (cond
     ((funcall get "modifier") (list :type (funcall get "modifier")))
     ((funcall get "side") (list :type (funcall get "side") :char (cdar (funcall get "grapheme"))))
     ((equal (caar (funcall get "kind")) "grapheme")
      (append (voxmacs-grammar--modifier (cons '("kind" ("scope" . "glyph")) bindings))
              (list :char (cdr (cadar (funcall get "kind"))))))
     (t
      (let* ((scope (or (cdar (funcall get "kind"))
                        (pcase (car (funcall get "pkind"))
                          (`("customplural" . ,word) (funcall voxmacs-grammar-custom-plural-function word))
                          (`(,_ . ,word) (cdr (assoc word voxmacs-grammar-plurals))))))
             (ordinal (lambda (b) (alist-get (intern (or (cdr (assoc "ordinal" b)) "")) (voxmacs-grammar--get 'ordinals))))
             (n (funcall ordinal bindings))
             (nth (lambda (b) (if (assoc "last" b) (- (or (funcall ordinal b) 1)) (funcall ordinal b))))
             (count (or (when-let* ((small (assoc "small" bindings))) (voxmacs-grammar--number small))
                        (when (funcall get "direction") 1)))
             (counted (when count (list :count count)))
             (every (and count (funcall get "every") '(:every t))))
        (cond
         ((funcall get "range")
          (let ((ends (seq-filter (lambda (b) (equal (car b) "nth")) bindings)))
            (list :type "range" :scope scope :index (funcall nth (cdar ends))
                  :to (funcall nth (cdadr ends)) :range (funcall get "range"))))
         ((funcall get "relative")
          (append (list :type "relative" :scope scope
                        :offset (* (or n 1) (if (equal (funcall get "relative") "previous") -1 1)))
                  counted every))
         ((and (funcall get "last") count)
          (append (list :type "ordinal" :scope scope :index (- count) :count count) every))
         ((funcall get "last") (list :type "ordinal" :scope scope :index (- (or n 1))))
         (n (append (list :type "ordinal" :scope scope :index n) counted every))
         (count (append (list :type "count" :scope scope
                              :count (if (equal (funcall get "direction") "backward") (- count) count))
                        every))
         ((funcall get "every") (list :type "every" :scope scope))
         ((funcall get "grand") (list :type "grand" :scope scope))
         (t (list :type "containing" :scope scope))))))))

(defun voxmacs-grammar--primitive (bindings)
  "Target plist from a primitive rule's BINDINGS.  A hat adds :shape when
spoken, and a numbered window (\"this split two\") adds :window."
  (let ((get (lambda (k) (cdr (assoc k bindings))))
        (window (assoc "small" bindings)))
    (cons :modifiers
          (cons (mapcar (lambda (m) (voxmacs-grammar--modifier (cdr m))) (funcall get "chain"))
                (append
                 (cond
                 ((funcall get "car")
                  (list :literal (string (voxmacs-grammar-letter-char (cdar (funcall get "grapheme"))))))
                 ((funcall get "numb") (list :literal (voxmacs-grammar--digits (assoc "number" bindings))))
                 ((funcall get "register") (list :mark "register" :letter (funcall get "letter")))
                 ((funcall get "hat")
                  (append (list :color (or (funcall get "color") "default") :letter (cdar (funcall get "hat")))
                          (when-let* ((shape (funcall get "shape"))) (list :shape shape))))
                 ((funcall get "line")
                  (let ((line (funcall get "line")))
                    (list :mark (cdar line) :number (voxmacs-grammar--number (cadr line)))))
                 (t (list :mark (or (funcall get "mark") (funcall get "custommark") "this"))))
                 (when window (list :window (voxmacs-grammar--number window))))))))

(defun voxmacs-grammar--span (bindings)
  "Target plist from a span rule's BINDINGS: a primitive, with :range
the connective's words (\"past\", \"slice until\") and :end the
primitive after them."
  (let* ((line (assoc "line" bindings))
         (ends (if line
                   (let ((start (voxmacs-grammar--primitive (seq-take-while (lambda (b) (not (equal (car b) "connective")))
                                                                            bindings))))
                     (list start (list :modifiers nil :mark (plist-get start :mark)
                                       :number (voxmacs-grammar--number (assoc "number" bindings)))))
                 (mapcar (lambda (b) (voxmacs-grammar--primitive (cdr b)))
                         (seq-filter (lambda (b) (equal (car b) "primitive")) bindings))))
         (range (when-let* ((words (cdr (assoc "connective" bindings)))) (mapconcat #'cdr words " "))))
    (cond
     ((not range) (car ends))
     ((cdr ends) (append (car ends) (list :range range :end (cadr ends))))
     (t (list :modifiers nil :mark "this" :range range :end (car ends))))))

(defun voxmacs-grammar--target (binding)
  "Target plist from BINDING, a target or span rule.  A list of several
spans is (:items TARGETS)."
  (if (equal (car binding) "span")
      (voxmacs-grammar--span (cdr binding))
    (let ((items (mapcar (lambda (b) (voxmacs-grammar--span (cdr b)))
                         (seq-filter (lambda (b) (equal (car b) "span")) (cdr binding)))))
      (if (cdr items) (list :items items) (car items)))))

(defun voxmacs-grammar--found (bindings text)
  "Target plist from a found rule's BINDINGS: TEXT searched for from the
cursor, backward when the searchback slot is bound."
  (append (list :modifiers (mapcar (lambda (m) (voxmacs-grammar--modifier (cdr m)))
                                   (cdr (assoc "chain" bindings)))
                :search text)
          (when (assoc "searchback" bindings) (list :backward t))))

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
      (:keys (if (equal name "keys")
                 (mapcar (lambda (k) (mapcan #'voxmacs-grammar--key-words (cdr k))) (cdr binding))
               (list (voxmacs-grammar--key-words binding))))
      ((guard (equal name "number")) (voxmacs-grammar--digits binding))
      ((guard (equal name "letters"))
       (mapconcat (lambda (l) (alist-get (intern (cdr l)) (voxmacs-grammar--get 'letters))) (cdr binding) ""))
      ((guard (equal name "typed")) (cdr (assoc (cdr binding) voxmacs-typed)))
      (_ (cdr binding)))))

(defun voxmacs-grammar-parse (text vocabulary)
  "Parse TEXT as a complete command in VOCABULARY, or return nil.
The vocabulary's meanings say what each binding means.  An action is
\(:action A :modifiers MODS :color C :letter L) for a hat, or (:action A
:modifiers MODS :mark M) for \"this\" or \"that\", where MODS apply from
the last to the first (see `voxmacs-grammar--modifier'); a range adds
:range R :end TARGET, a list is (:action A :items TARGETS), and text
searched for is (:action A :modifiers MODS :search TEXT), with
:backward t for \"seek back\".  The meanings' targets name the rules
that are targets, and the slot whose words a target searches for.  A second target follows as :destination TARGET.  Anything else is
\(:command C), C the words that name it, such as \"scratch that\" or
\"scroll up\".  Either has the fields its other words fill, in the order
of `voxmacs-grammar--fields': (:command \"scroll up\" :count 3).  In a
chain the commands after the first follow as :then COMMANDS."
  (when-let* ((chain (voxmacs-grammar-parse-chain text vocabulary)))
    (append (cdar chain) (when (cdr chain) (list :then (mapcar #'cdr (cdr chain)))))))

(defun voxmacs-grammar-parse-chain (text vocabulary)
  "Parse TEXT as one or more commands in VOCABULARY, or return nil.
Return a list of (WORDS . COMMAND): each command's own words, and the
command as `voxmacs-grammar-parse' returns one."
  (let* ((text (voxmacs-grammar-normalize text))
         (commands (voxmacs-grammar--commands text vocabulary))
         (drop (voxmacs-grammar--get 'drop)))
    (cond
     ((null commands) nil)
     ((or (equal text drop) (string-suffix-p (concat " " drop) text)) (list (list text :command drop)))
     ((and (null (cdr commands)) (equal (cdr (assoc "text" (caar commands))) text))
      (list (list text :command "prose" :text text)))
     (t (catch 'none
          (mapcar (lambda (c)
                    (let ((words (string-join (cdr c) " ")))
                      (cons words (or (voxmacs-grammar--command (car c) words) (throw 'none nil)))))
                  commands))))))

(defun voxmacs-grammar--command (bindings text)
  "The command BINDINGS, parsed from TEXT, mean, or nil."
  (let ((meanings (voxmacs-grammar--get 'meanings))
        action command fields targets taken)
    (pcase-dolist ((and b `(,name . ,value)) bindings)
      (let ((slot (intern name)))
        (when-let* ((takes (alist-get slot (alist-get 'targets meanings))))
          (push (if (equal takes "") (voxmacs-grammar--target b)
                  (voxmacs-grammar--found value (cdr (assoc takes bindings))))
                targets)
          (unless (equal takes "") (push takes taken)))
        (when (and (not action) (member name (alist-get 'actions meanings))) (setq action value))
        (when-let* ((head (and (not command)
                               (if (string-prefix-p "{" name) "" (alist-get slot (alist-get 'commands meanings))))))
          (setq command (if (equal head "") value head)))
        (when-let* ((field (and (not (member name taken)) (alist-get slot (alist-get 'fields meanings)))))
          (let ((key (intern (concat ":" field))))
            (setf (plist-get fields key) (voxmacs-grammar--value key b))))))
    (setq targets (nreverse targets)
          fields (mapcan (lambda (k) (when (plist-get fields k) (list k (plist-get fields k))))
                         voxmacs-grammar--fields))
    (cond
     (action (append (list :action action)
                     ;; "drag up" alone drags the line at the cursor.
                     (or (car targets) '(:modifiers nil :mark "this"))
                     fields
                     (when (cdr targets) (list :destination (cadr targets)))))
     (command (cons :command (cons command fields)))
     ((equal text (voxmacs-grammar-wake-phrase)) (list :command "wake")))))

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

(defun voxmacs-grammar-protocol-vocabulary (vocabulary)
  "Grammar object for a `set_vocabulary' message for VOCABULARY."
  (let* ((templates (voxmacs-grammar-templates vocabulary))
         (rules (voxmacs-grammar-rules vocabulary))
         (text (string-join (append templates (mapcan (lambda (r) (copy-sequence (cdr r))) rules)) " "))
         (used (seq-filter (lambda (s) (string-search (format "<%s>" (car s)) text))
                           (voxmacs-grammar-slots))))
    `((slots . ,(or (mapcar (lambda (s) (cons (intern (car s)) (vconcat (mapcar #'voxmacs-grammar--spoken (cdr s)))))
                            used)
                    (make-hash-table)))
      ,@(when rules
          `((rules . ,(mapcar (lambda (r) (cons (intern (car r))
                                                (vconcat (mapcar (lambda (a) (voxmacs-grammar--said a t)) (cdr r)))))
                              rules))))
      (templates . ,(vconcat (mapcar (lambda (tm) (voxmacs-grammar--said tm t)) templates)))
      ,@(when used
          `((numbers . ,(vconcat (mapcar (lambda (n) (voxmacs-grammar--spoken (symbol-name (car n))))
                                         (voxmacs-grammar--get 'numbers))))))
      ,@(when (voxmacs-grammar-chained-p vocabulary)
          `((chain (separator . ,(voxmacs-grammar--get 'chain 'separator))
                   (ender . ,(voxmacs-grammar--get 'chain 'ender))
                   (ends . ,(vconcat (mapcar (lambda (tm) (voxmacs-grammar--said tm t))
                                             (voxmacs-grammar--get 'chain 'ends))))
                   (drop . ,(voxmacs-grammar--get 'drop))))))))

(provide 'voxmacs-grammar)
;;; voxmacs-grammar.el ends here
