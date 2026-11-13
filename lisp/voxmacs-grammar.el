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
vocabulary's word lists (letters, actions, scopes, colors, symbols...),
as Cursorless's spoken form files.  Fixed phrases such as \"scratch
that\" keep their words.  For example, (\"air\" . \"alpha\") makes the
letter a \"alpha\" and (\"start of\" . \"beginning of\") renames the
modifier.  An entry in several lists is renamed in each."
  :type '(alist :key-type string :value-type string)
  :group 'voxmacs
  :initialize #'custom-initialize-default
  :set (lambda (symbol value)
         (set-default symbol value)
         (setq voxmacs-grammar--runtime-tick (1+ voxmacs-grammar--runtime-tick))
         (run-hooks 'voxmacs-grammar-change-hook)))

(defun voxmacs-grammar--spoken (entry)
  "How ENTRY, a word list entry, is said, after `voxmacs-spoken-forms'."
  (alist-get entry voxmacs-spoken-forms entry nil #'equal))

(defun voxmacs-grammar-slots ()
  "Slots as an alist of (NAME-STRING . WORDS)."
  (mapcar (lambda (s)
            (let ((name (symbol-name (car s))))
              (cons name (cdr (or (assoc name voxmacs-grammar--runtime-slots) s)))))
          (voxmacs-grammar--get 'slots)))

(defun voxmacs-grammar--parts (vocabulary)
  "The vocabularies VOCABULARY is made of: its mix, or itself."
  (or (mapcar #'intern (alist-get vocabulary (voxmacs-grammar--get 'mixes)))
      (list vocabulary)))

(defun voxmacs-grammar-templates (vocabulary)
  "Templates of VOCABULARY (a symbol such as `awake'), with <wake> filled
in.  Commands may end with the drop phrase (\"cancel cancel\"), which
throws the utterance away."
  (let ((wake (voxmacs-grammar-wake-phrase))
        (drop (voxmacs-grammar--get 'commands 'drop)))
    (mapcar (lambda (tm)
              (string-replace "<wake>" wake
                              (if (or (not drop) (equal tm drop) (string-search "<wake>" tm)
                                      (string-search "<text>" tm))
                                  tm
                                (format "%s [%s]" tm drop))))
            (delete-dups (mapcan (lambda (part) (copy-sequence (voxmacs-grammar--get 'templates part)))
                                 (voxmacs-grammar--parts vocabulary))))))

(defun voxmacs-grammar-letter-char (word)
  "Return the character that grapheme WORD (a letter, digit or symbol
word) names, or nil for \"special\"."
  (if-let* ((s (or (alist-get (intern word) (voxmacs-grammar--get 'letters))
                   (alist-get (intern word) (voxmacs-grammar--get 'symbols)))))
      (string-to-char s)
    (when-let* ((n (alist-get (intern word) (voxmacs-grammar--get 'numbers))))
      (when (< n 10) (+ ?0 n)))))

(defun voxmacs-grammar-graphemes ()
  "Characters that have a grapheme word."
  (delq nil (mapcar #'voxmacs-grammar-letter-char
                    (append (voxmacs-grammar--get 'slots 'letter) (voxmacs-grammar--get 'slots 'symbol)
                            (voxmacs-grammar--get 'slots 'zero) (voxmacs-grammar--get 'slots 'unit)))))

(defun voxmacs-grammar-language (spoken)
  "The language name, as Org source blocks use, that SPOKEN names."
  (alist-get (intern spoken) (voxmacs-grammar--get 'languages)))

(defun voxmacs-grammar-colors ()
  (alist-get "color" (voxmacs-grammar-slots) nil nil #'equal))

(defun voxmacs-grammar-normalize (text)
  (string-join (split-string (downcase text)) " "))

;;;; Templates

(defun voxmacs-grammar--tokenize (template)
  (split-string (replace-regexp-in-string "\\([][]\\)" " \\1 " (downcase template))))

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
                        (voxmacs-grammar-rules vocabulary))))
    (list :templates (mapcar #'voxmacs-grammar--parse-template (voxmacs-grammar-templates vocabulary))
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
BINDINGS are newest first; a rule binds (NAME . SUB-BINDINGS) in order."
  (if (null nodes)
      (funcall k words bindings)
    (let ((next (lambda (rest bs) (voxmacs-grammar--match g (cdr nodes) rest bs k))))
      (pcase (car nodes)
        (`(:optional ,inner)
         (voxmacs-grammar--match g inner words bindings next)
         (funcall next words bindings))
        ('(:slot "text")
         (when words
           (funcall k nil (cons (cons "text" (string-join words " ")) bindings))))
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
           (funcall next (cdr words) bindings)))))))

(defun voxmacs-grammar--bindings (text vocabulary)
  "Bindings of the best full parse of TEXT, in order, or `none'.
A parse without free words beats one with them, and among those the
one with the fewest free words wins."
  (let ((g (voxmacs-grammar--compiled vocabulary))
        (words (split-string text))
        (best 'none) best-free)
    (catch 'exact
      (dolist (tm (plist-get g :templates))
        (voxmacs-grammar--match
         g tm words nil
         (lambda (rest bs)
           (unless rest
             (let ((free (if (equal (caar bs) "text") (length (split-string (cdar bs))) 0)))
               (when (or (eq best 'none) (< free best-free))
                 (setq best (reverse bs) best-free free))))))
        (when (eql best-free 0) (throw 'exact nil))))
    best))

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
relative scope (negative for \"previous\"), :count for how many a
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
                        (alist-get (intern (or (cdar (funcall get "pkind")) "")) (voxmacs-grammar--get 'plurals))))
             (n (alist-get (intern (or (funcall get "ordinal") "")) (voxmacs-grammar--get 'ordinals)))
             (count (or (when-let* ((small (assoc "small" bindings))) (voxmacs-grammar--number small))
                        (when (funcall get "direction") 1)))
             (counted (when count (list :count count)))
             (every (and count (funcall get "every") '(:every t))))
        (cond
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
                 ((funcall get "grapheme")
                  (append (list :color (or (funcall get "color") "default") :letter (cdar (funcall get "grapheme")))
                          (when-let* ((shape (funcall get "shape"))) (list :shape shape))))
                 ((funcall get "line")
                  (let ((line (funcall get "line")))
                    (list :mark (cdar line) :number (voxmacs-grammar--number (cadr line)))))
                 (t (list :mark (or (funcall get "mark") "this"))))
                 (when window (list :window (voxmacs-grammar--number window))))))))

(defun voxmacs-grammar--span (bindings)
  "Target plist from a span rule's BINDINGS: a primitive, with :range
and :end the primitive after the range word."
  (let* ((line (assoc "line" bindings))
         (ends (if line
                   (let ((start (voxmacs-grammar--primitive (seq-take-while (lambda (b) (not (equal (car b) "range")))
                                                                            bindings))))
                     (list start (list :modifiers nil :mark (plist-get start :mark)
                                       :number (voxmacs-grammar--number (assoc "number" bindings)))))
                 (mapcar (lambda (b) (voxmacs-grammar--primitive (cdr b)))
                         (seq-filter (lambda (b) (equal (car b) "primitive")) bindings))))
         (range (cdr (assoc "range" bindings))))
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

(defun voxmacs-grammar--action-fields (bindings)
  "The plist of command fields, such as :name, that BINDINGS fill, as the
vocabulary's action fields say."
  (let ((fields (voxmacs-grammar--get 'actions 'fields)))
    (mapcan (lambda (b)
              (when-let* ((field (alist-get (intern (car b)) fields)))
                (list (intern (concat ":" field)) (cdr b))))
            bindings)))

(defun voxmacs-grammar-parse (text vocabulary)
  "Parse TEXT as a complete command in VOCABULARY, or return nil.
An action is (:action A :modifiers MODS :color C :letter L) for a hat,
or (:action A :modifiers MODS :mark M) for \"this\" or \"that\", where
MODS apply from the last to the first (see `voxmacs-grammar--modifier');
a range adds :range R :end TARGET, and a list is (:action A :items
TARGETS).  A second target follows as :position P :destination TARGET,
with P nil for \"swap\".  Dictation is
(:command \"dictate\" :formatter F :text WORDS); an Emacs command
\(:command \"run\" :name SPOKEN); a forced language (:command \"force\"
:language SPOKEN); the other commands (:command NAME),
such as \"undo\"."
  (let* ((text (voxmacs-grammar-normalize text))
         (bindings (voxmacs-grammar--bindings text vocabulary))
         (get (lambda (k) (cdr (assoc k bindings)))))
    (cond
     ((eq bindings 'none) nil)
     ((let ((drop (voxmacs-grammar--get 'commands 'drop)))
        (or (equal text drop) (string-suffix-p (concat " " drop) text)))
      (list :command "drop"))
     ((equal (funcall get "text") text) (list :command "prose" :text text))
     ((voxmacs-grammar--dictation-command text bindings))
     ((voxmacs-grammar--window-command text bindings))
     ((voxmacs-grammar--number-command text bindings))
     ((voxmacs-grammar--key-command text bindings))
     ((seq-find (lambda (b) (member (car b) (voxmacs-grammar--get 'actions 'slots))) bindings)
      (let ((targets (seq-filter (lambda (b) (member (car b) '("target" "span"))) bindings)))
        (append (list :action (cdr (seq-find (lambda (b) (member (car b) (voxmacs-grammar--get 'actions 'slots)))
                                             bindings)))
                ;; "drag up" alone drags the line at the cursor.
                (if targets (voxmacs-grammar--target (car targets)) '(:modifiers nil :mark "this"))
                (voxmacs-grammar--action-fields bindings)
                (when (cdr targets) (list :destination (voxmacs-grammar--target (cadr targets)))))))
     ((and (funcall get "text") (not (funcall get "formatter")))
      (list :command "prose" :text (funcall get "text")))
     ((funcall get "text")
      (list :command "dictate" :formatter (funcall get "formatter") :text (funcall get "text")))
     ((funcall get "language") (list :command "force" :language (funcall get "language")))
     ((funcall get "emacs") (list :command "run" :name (funcall get "emacs")))
     ((equal text (voxmacs-grammar-wake-phrase)) (list :command "wake"))
     (t (when-let* ((cmd (rassoc text (voxmacs-grammar--get 'commands))))
          (list :command (symbol-name (car cmd))))))))

(defconst voxmacs-grammar--units
  '(("line" . "line") ("lines" . "line") ("word" . "word") ("words" . "word")
    ("character" . "char") ("characters" . "char"))
  "What a motion counts, by its spoken word.")

(defun voxmacs-grammar--dictation-command (text bindings)
  "A mode switch as (:command \"mode\" :name MODE), or one of dictation
mode's commands: (:command \"next\" :name N) or (:command \"reformat\"
:name N), N being \"cap\", \"no cap\" or \"no space\"; a motion as
\(:command C :name DIRECTION :count N :unit UNIT), C being \"go\",
\"select\" or \"delete\"; (:command \"spell\" :formatter F :text
LETTERS); (:command \"format\" :formatter F); (:command \"recent\" :name
N :count C); (:command \"vocab\" :text PHRASE) or (:command \"replace\"
:text PHRASE)."
  (let* ((text (string-remove-suffix (concat " " (voxmacs-grammar--get 'commands 'drop)) text))
         (words (split-string text))
         (get (lambda (k) (cdr (assoc k bindings))))
         (count (when-let* ((n (assoc "small" bindings))) (voxmacs-grammar--number n))))
    (cond
     ((when-let* ((mode (rassoc text (voxmacs-grammar--get 'modes))))
        (list :command "mode" :name (symbol-name (car mode)))))
     ((member text '("capital" "no cap" "no space"))
      (list :command "next" :name (string-replace "capital" "cap" text)))
     ((member text '("capital that" "no cap that" "no space that"))
      (list :command "reformat" :name (string-replace "capital" "cap" (string-remove-suffix " that" text))))
     ((member text '("go line start" "go line end"))
      (list :command "go" :name (string-remove-prefix "go " text) :count nil :unit nil))
     ((or (assoc "vertical" bindings) (assoc "horizontal" bindings))
      (list :command (if (equal (car words) "clear") "delete" (car words)) :name (cadr words)
            :count count :unit (cdr (assoc (car (last words)) voxmacs-grammar--units))))
     ((string-prefix-p "spell that " text)
      (list :command "spell" :formatter (funcall get "formatter")
            :text (mapconcat (lambda (l) (alist-get (intern (cdr l)) (voxmacs-grammar--get 'letters)))
                             (funcall get "letters") "")))
     ((string-prefix-p "format selection " text)
      (list :command "format" :formatter (funcall get "formatter")))
     ((string-prefix-p "recent " text) (list :command "recent" :name (cadr words) :count count))
     ((string-prefix-p "copy to vocabulary" text) (list :command "vocab" :text (funcall get "text")))
     ((string-prefix-p "copy to replacements as " text) (list :command "replace" :text (funcall get "text"))))))

(defun voxmacs-grammar--window-command (text bindings)
  "\"split <direction> [<n>]\" or \"go split <n>\" as (:command \"split\"
:name N :count C), N being \"go\" for the latter; \"tab <direction>\" as
\(:command \"tab\" :name N)."
  (let ((words (split-string (string-remove-suffix (concat " " (voxmacs-grammar--get 'commands 'drop)) text)))
        (count (when-let* ((n (assoc "small" bindings))) (voxmacs-grammar--number n))))
    (pcase words
      (`("split" ,name . ,_) (list :command "split" :name name :count count))
      (`("go" "split" . ,_) (list :command "split" :name "go" :count count))
      (`("tab" ,name) (list :command "tab" :name name)))))

(defun voxmacs-grammar--number-command (text bindings)
  "\"number <number>\" as (:command \"type\" :text DIGITS), or a repeat as
\(:command \"repeat\" :count N), N being how many more times the last
command runs: \"three times\" runs it twice more, \"repeat that three
times\" three times more."
  (let ((num (seq-find (lambda (b) (member (car b) '("small" "number"))) bindings))
        (text (string-remove-suffix (concat " " (voxmacs-grammar--get 'commands 'drop)) text)))
    (cond
     ((string-prefix-p "number " text) (list :command "type" :text (voxmacs-grammar--digits num)))
     ((member text '("twice" "again")) (list :command "repeat" :count 1))
     ((string-prefix-p "repeat that" text)
      (list :command "repeat" :count (if num (voxmacs-grammar--number num) 1)))
     ((and num (string-suffix-p " times" text))
      (list :command "repeat" :count (1- (voxmacs-grammar--number num)))))))

(defun voxmacs-grammar--key-words (bindings)
  "A key's modifier and key words, from its BINDINGS."
  (mapcan (lambda (b) (if (consp (cdr b)) (voxmacs-grammar--key-words (cdr b)) (list (cdr b))))
          bindings))

(defun voxmacs-grammar--key-command (text bindings)
  "Key presses as (:command \"key\" :keys KEYS), each key its modifier
words and then its key word; spelling and typed symbols as (:command
\"type\" :text STRING); a paired symbol as (:command \"pair\" :name P);
an abbreviation as (:command \"brief\" :name SPOKEN); a macro command
as (:command \"macro\" :name WORD), with :text naming a saved macro."
  (let ((text (string-remove-suffix (concat " " (voxmacs-grammar--get 'commands 'drop)) text))
        (b (car bindings)))
    (cond
     ((string-prefix-p "macro " text)
      (append (list :command "macro" :name (cadr (split-string text)))
              (when-let* ((name (or (cdr (assoc "text" bindings)) (cdr (assoc "macro" bindings)))))
                (list :text name))))
     ((equal (car b) "abbreviation") (list :command "brief" :name (cdr b)))
     ((or (string-prefix-p "spell " text) (string-prefix-p "ship " text))
      (let ((letters (mapconcat (lambda (l) (alist-get (intern (cdr l)) (voxmacs-grammar--get 'letters))) (cdr b) "")))
        (list :command "type" :text (if (string-prefix-p "ship " text) (upcase letters) letters))))
     ((equal (car b) "typed") (list :command "type" :text (alist-get (intern (cdr b)) (voxmacs-grammar--get 'typed))))
     ((and (equal (car b) "pair") (null (cdr bindings))) (list :command "pair" :name (cdr b)))
     ((equal (car b) "keys")
      (list :command "key" :keys (mapcar (lambda (k) (voxmacs-grammar--key-words (cdr k))) (cdr b))))
     ((equal (car b) "mods") (list :command "key" :keys (list (voxmacs-grammar--key-words bindings))))
     ((member (car b) '("letter" "symbol" "arrow" "specialkey" "fkey"))
      (list :command "key" :keys (list (list (cdr b))))))))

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
          `((rules . ,(mapcar (lambda (r) (cons (intern (car r)) (vconcat (cdr r))))
                              rules))))
      (templates . ,(vconcat templates)))))

(provide 'voxmacs-grammar)
;;; voxmacs-grammar.el ends here
