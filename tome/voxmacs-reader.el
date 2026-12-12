;;; voxmacs-reader.el --- Tome's targets and fields from a parse -*- lexical-binding: t -*-

;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:

;; Reads the targets and fields of a command the helper parsed, from
;; its bindings, by the roles Tome's meanings give its slots and rules.

;;; Code:

(require 'voxmacs-grammar)
(require 'voxmacs-parse)
(require 'voxmacs-words)
(require 'voxmacs-scopes)

(defvar voxmacs-reader-custom-plural-function #'voxmacs-scopes--plural-scope
  "Function from a word of the customplural slot to the scope it names.")

(defun voxmacs-reader--digits (binding)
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
                           (if (cdr sub) (string-to-number (voxmacs-reader--digits (cadr sub))) 0))))
     (t (mapconcat #'voxmacs-reader--digits sub "")))))

(defun voxmacs-reader--number (binding)
  (string-to-number (voxmacs-reader--digits binding)))

(defconst voxmacs-reader-roles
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
    ("custom-plural" . "a plural word `voxmacs-reader-custom-plural-function' reads")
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

(defvar voxmacs-reader--target-roles nil
  "Cons of the vocabulary and its roles as a hash table.")

(defun voxmacs-reader--role (name)
  "The role the vocabulary gives the slot or rule NAME, or nil."
  (let ((vocab (voxmacs-grammar-vocabulary)))
    (unless (eq (car voxmacs-reader--target-roles) vocab)
      (let ((table (make-hash-table :test #'equal))
            (roles (alist-get 'roles (alist-get 'meanings vocab))))
        (pcase-dolist (`(,name . ,role) roles)
          (puthash (symbol-name name) role table))
        (setq voxmacs-reader--target-roles (cons vocab table))))
    (gethash name (cdr voxmacs-reader--target-roles))))

(defun voxmacs-reader--with (role bindings)
  "The first of BINDINGS whose slot or rule has ROLE, or nil."
  (seq-find (lambda (b) (equal (voxmacs-reader--role (car b)) role)) bindings))

(defun voxmacs-reader--modifier (bindings)
  "Modifier plist from a modifier rule's BINDINGS: (:type TYPE :scope SCOPE),
with :index for an ordinal (negative from the end), :offset for a
relative scope (negative for \"previous\"), :index, :to and :range
for an ordinal range (\"first past third\"), :count for how many a
spoken number takes (type \"count\" from the target's own, negative
backward) and :every t to make them separate targets; or (:type WORD)
for a modifier such as \"inside\"."
  (let* ((get (lambda (role) (cdr (voxmacs-reader--with role bindings))))
         (kind (funcall get "scope"))
         (glyph (when (equal (voxmacs-reader--role (caar kind)) "character") (cdr (cadar kind)))))
    (cond
     ((funcall get "simple-modifier") (list :type (funcall get "simple-modifier")))
     ((funcall get "side") (list :type (funcall get "side") :char (cdar (funcall get "character"))))
     (t
      (let* ((scope (or (and glyph "glyph")
                        (cdar kind)
                        (pcase (car (funcall get "plural-scope"))
                          (`(,name . ,word)
                           (if (equal (voxmacs-reader--role name) "custom-plural")
                               (funcall voxmacs-reader-custom-plural-function word)
                             (cdr (assoc word voxmacs-words-plurals)))))))
             (ordinal (lambda (b) (alist-get (intern (or (cdr (assoc "ordinal" b)) "")) (voxmacs-grammar--get 'ordinals))))
             (n (funcall ordinal bindings))
             (last (lambda (b) (voxmacs-reader--with "last" b)))
             (nth (lambda (b) (if (funcall last b) (- (or (funcall ordinal b) 1)) (funcall ordinal b))))
             (count (or (when-let* ((small (assoc "small" bindings))) (voxmacs-reader--number small))
                        (when (funcall get "direction") 1)))
             (counted (when count (list :count count)))
             (every (and count (funcall get "every") '(:every t))))
        (append
         (cond
          ((funcall get "range")
           (let ((ends (seq-filter (lambda (b) (equal (voxmacs-reader--role (car b)) "ordinal-or-last")) bindings)))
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

(defun voxmacs-reader--modifiers (bindings)
  "The modifier plists of the modifiers among BINDINGS."
  (mapcar (lambda (m) (voxmacs-reader--modifier (cdr m)))
          (cdr (voxmacs-reader--with "modifiers" bindings))))

(defun voxmacs-reader--primitive (bindings)
  "Target plist from a primitive rule's BINDINGS.  A hat adds :shape when
spoken, and a numbered window (\"this split two\") adds :window."
  (let ((get (lambda (role) (cdr (voxmacs-reader--with role bindings))))
        (window (assoc "small" bindings)))
    (cons :modifiers
          (cons (voxmacs-reader--modifiers bindings)
                (append
                 (cond
                 ((funcall get "literal-character")
                  (let ((word (cdar (funcall get "character"))))
                    (list :literal (string (or (voxmacs-words-letter-char word)
                                               (user-error "\"%s\" names no character" word))))))
                 ((funcall get "literal-number") (list :literal (voxmacs-reader--digits (assoc "number" bindings))))
                 ((funcall get "register") (list :mark "register" :letter (cdr (assoc "letter" bindings))))
                 ((funcall get "hat")
                  (append (list :color (or (funcall get "hat-color") "default") :letter (cdar (funcall get "hat")))
                          (when-let* ((shape (funcall get "hat-shape"))) (list :shape shape))))
                 ((funcall get "line")
                  (let ((line (funcall get "line")))
                    (list :mark (cdar line) :number (voxmacs-reader--number (cadr line)))))
                 (t (list :mark (or (funcall get "mark") "this"))))
                 (when window (list :window (voxmacs-reader--number window))))))))

(defun voxmacs-reader--span (bindings)
  "Target plist from a span rule's BINDINGS: a primitive, with :range
the connective's words (\"past\", \"slice until\") and :end the
primitive after them."
  (let* ((connective (lambda (b) (equal (voxmacs-reader--role (car b)) "connective")))
         (ends (if (voxmacs-reader--with "line" bindings)
                   (let ((start (voxmacs-reader--primitive (seq-take-while (lambda (b) (not (funcall connective b)))
                                                                            bindings))))
                     (list start (list :modifiers nil :mark (plist-get start :mark)
                                       :number (voxmacs-reader--number (assoc "number" bindings)))))
                 (mapcar (lambda (b) (voxmacs-reader--primitive (cdr b)))
                         (seq-filter (lambda (b) (equal (voxmacs-reader--role (car b)) "primitive")) bindings))))
         (range (when-let* ((words (cdr (seq-find connective bindings)))) (mapconcat #'cdr words " "))))
    (cond
     ((not range) (car ends))
     ((cdr ends) (append (car ends) (list :range range :end (cadr ends))))
     (t (list :modifiers nil :mark "this" :range range :end (car ends))))))

(defun voxmacs-reader-target (bindings)
  "Target plist from a list's BINDINGS, as the rule `voxmacs-target'
gives them.  A list of several spans is (:items TARGETS)."
  (let ((items (mapcar (lambda (b) (voxmacs-reader--span (cdr b)))
                       (seq-filter (lambda (b) (equal (voxmacs-reader--role (car b)) "span")) bindings))))
    (if (cdr items) (list :items items) (car items))))

(defun voxmacs-reader--target (binding)
  "Target plist from BINDING, a list or a span."
  (if (equal (voxmacs-reader--role (car binding)) "span")
      (voxmacs-reader--span (cdr binding))
    (voxmacs-reader-target (cdr binding))))

(defun voxmacs-reader--found (bindings text)
  "Target plist from a found rule's BINDINGS: TEXT searched for from the
cursor, backward when a binding has the backward role."
  (append (list :modifiers (voxmacs-reader--modifiers bindings) :search text)
          (when (voxmacs-reader--with "backward" bindings) (list :backward t))))

(defconst voxmacs-reader--fields '(:position :name :snippet :formatter :text :language :count :keys :unit)
  "Command fields, in the order a parse lists them.")

(defun voxmacs-reader--key-words (binding)
  "A key's modifier and key words, from its BINDING."
  (if (consp (cdr binding)) (mapcan #'voxmacs-reader--key-words (cdr binding)) (list (cdr binding))))

(defun voxmacs-reader--value (field binding)
  "What BINDING fills FIELD with: a number's count or digits, the letters
spelled, a typed symbol's text, keys, or the words themselves."
  (let ((name (car binding)))
    (pcase field
      (:count (voxmacs-reader--number binding))
      (:keys (if (equal (voxmacs-reader--role name) "keys")
                 (mapcar (lambda (k) (mapcan #'voxmacs-reader--key-words (cdr k))) (cdr binding))
               (list (voxmacs-reader--key-words binding))))
      ((guard (equal name "number")) (voxmacs-reader--digits binding))
      ((guard (equal (voxmacs-reader--role name) "spelling"))
       (mapconcat (lambda (l) (alist-get (intern (cdr l)) (voxmacs-grammar--get 'letters))) (cdr binding) ""))
      ((guard (equal (voxmacs-reader--role name) "typed")) (cdr (assoc (cdr binding) voxmacs-typed)))
      (_ (cdr binding)))))

(defun voxmacs-reader--capture-target (capture command)
  "The target plist the CAPTURE of COMMAND names: a list, a span, or text
searched for, as the vocabulary's targets say."
  (let-alist command
    (let* ((captures (voxmacs-parse-captures .parts))
           (binding (voxmacs-parse-binding capture command))
           (takes (alist-get (intern (car binding)) (voxmacs-grammar--get 'meanings 'targets))))
      (if (equal takes "")
          (voxmacs-reader--target binding)
        (voxmacs-reader--found
         (cdr binding) (seq-some (pcase-lambda (`(,name . ,part))
                                   (and (equal (alist-get 'ref part) takes) (alist-get (intern name) .values)))
                                 captures))))))

(defun voxmacs-reader-read (command)
  "What COMMAND, as the helper parsed it, says after the action or
command it names: an action's target, as `voxmacs-reader-target' reads
one, then its fields in the order of `voxmacs-reader--fields', then a
second target as :destination; a command's fields alone."
  (let-alist command
    (let ((fields (mapcan (lambda (key)
                            (when-let* ((capture (alist-get (intern (substring (symbol-name key) 1))
                                                            .meanings.fields)))
                              (list key (voxmacs-reader--value key (voxmacs-parse-binding capture command)))))
                          voxmacs-reader--fields)))
      (if .meanings.action
          (let ((targets (mapcar (lambda (capture) (voxmacs-reader--capture-target capture command))
                                 .meanings.targets)))
            (append
             ;; "drag up" alone drags the line at the cursor.
             (or (car targets) '(:modifiers nil :mark "this"))
             fields
             (when (cdr targets) (list :destination (cadr targets)))))
        fields))))

(setq voxmacs-parse-read-function #'voxmacs-reader-read)

;;;; phony-stdlib's interfaces

(setq voxmacs-stdlib-module 'voxmacs)

;; While voxmacs is phony's engine, `voxmacs--provide-stdlib' has
;; phony-stdlib's letter, digit, number and ordinal said with the
;; vocabulary's words.  A user's own provider still wins.

(with-eval-after-load 'phony-stdlib
  (phony-defun voxmacs-stdlib/letter ((word voxmacs-letter))
    :module voxmacs :interactive nil :provides letter
    (voxmacs-words-letter-char word))
  (phony-defun voxmacs-stdlib/digit ((word (| voxmacs-zero voxmacs-unit)))
    :module voxmacs :interactive nil :provides digit
    (alist-get (intern word) (voxmacs-grammar--get 'numbers)))
  (phony-defun voxmacs-stdlib/number ((bindings voxmacs-number))
    :module voxmacs :interactive nil :provides number
    (voxmacs-reader--number (cons "number" bindings)))
  (phony-defun voxmacs-stdlib/ordinal ((word voxmacs-ordinal))
    :module voxmacs :interactive nil :provides ordinal
    (alist-get (intern word) (voxmacs-grammar--get 'ordinals))))

(provide 'voxmacs-reader)
;;; voxmacs-reader.el ends here
