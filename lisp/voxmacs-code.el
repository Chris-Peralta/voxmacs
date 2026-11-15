;;; voxmacs-code.el --- Code in the language at point -*- lexical-binding: t -*-

;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:

;; "math plus", "is equal", "put return", "type integer", "returns
;; string", "funky get user" and the shipped snippets type code in the
;; language at point: the buffer's, a code block's or the forced one.
;; Each language is a table of `voxmacs-define-language'.  The words of
;; every language are heard everywhere, so a change of language changes
;; no vocabulary, and a word the language lacks refuses.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'voxmacs-dictate)
(require 'voxmacs-languages)

(defvar voxmacs-code-languages nil
  "Alist of (LANGUAGE . PROPERTIES), from `voxmacs-define-language'.")

(defconst voxmacs-code--word-properties '(:operators :comparisons :keywords :types :snippets)
  "The properties that are alists from words.")

(defvar voxmacs-code--words nil
  "(LANGUAGES . ALIST) caching `voxmacs-code-words' for LANGUAGES.")

(defun voxmacs-define-language (language &rest properties)
  "Say how voice commands write code in LANGUAGE, a name as Org source
blocks use (\"python\").  PROPERTIES:
  :operators    alist from the words after \"math\" to what they type
  :comparisons  the same for \"is\"
  :keywords     the same for \"put\"
  :types        the same for \"type\" and \"returns\"
  :returns      a format typing a type after a function's parameters
  :function     (BEFORE . AFTER) for \"funky\", formats of the name
  :naming       the formatter word that writes function names
  :snippets     alist from snippet names to yasnippet templates
What a word types is a string, or (BEFORE . AFTER) with point left
between.  Defining a language again adds to it: its words join those it
has, replacing any of the same name, and other properties replace
theirs.  The words reach their slots, so a new word is heard at once."
  (let ((props (copy-sequence (cdr (assoc language voxmacs-code-languages)))))
    (while properties
      (let ((key (pop properties)) (value (pop properties)))
        (setq props (plist-put props key
                               (if (memq key voxmacs-code--word-properties)
                                   (append value (seq-remove (lambda (e) (assoc (car e) value))
                                                             (plist-get props key)))
                                 value)))))
    (setq voxmacs-code--words nil)
    (setf (alist-get language voxmacs-code-languages nil nil #'equal) props)))

(defun voxmacs-code-words (property)
  "The words of PROPERTY in every language, sorted."
  (unless (and voxmacs-code--words (eq (car voxmacs-code--words) voxmacs-code-languages))
    (setq voxmacs-code--words (list voxmacs-code-languages)))
  (or (alist-get property (cdr voxmacs-code--words))
      (setf (alist-get property (cdr voxmacs-code--words))
            (sort (delete-dups (mapcan (lambda (l) (mapcar #'car (plist-get (cdr l) property)))
                                       voxmacs-code-languages))
                  #'string<))))

(defun voxmacs-code-language ()
  "The name and properties of the language at point, or refuse."
  (let ((name (voxmacs-languages-name (point))))
    (or (assoc name voxmacs-code-languages)
        (user-error "voxmacs writes no code in %s" (or name major-mode)))))

(defun voxmacs-code-value (property word &optional language)
  "What WORD of PROPERTY types in LANGUAGE, (NAME . PROPERTIES), or the
language at point, or refuse."
  (pcase-let ((`(,name . ,props) (or language (voxmacs-code-language))))
    (or (cdr (assoc word (plist-get props property)))
        (user-error "%s has no %s \"%s\"" name
                    (substring (symbol-name property) 1 -1) word))))

(defun voxmacs-code-insert (typed)
  "Insert TYPED, a string or (BEFORE . AFTER) with point left between,
replacing an active region.  Spaces are dropped where the text before
or after point already has one, and one is added between it and a word
on either side.  Return markers around it."
  (voxmacs-dictate-delete-selection)
  (pcase-let ((`(,before . ,after) (if (consp typed) typed (cons typed ""))))
    (let ((prev (char-before)))
      (cond ((or (bolp) (memq (char-syntax prev) '(?\s ?\()))
             (setq before (string-trim-left before " +")))
            ((and (memq (char-syntax prev) '(?w ?_)) (string-match-p "\\`[[:alnum:]_(]" before))
             (setq before (concat " " before)))))
    (when (and (string-empty-p after) (memq (char-after) '(?\s ?\t)))
      (setq before (string-trim-right before " +")))
    (when (and (char-after) (memq (char-syntax (char-after)) '(?w ?_))
               (string-match-p "[[:alnum:]_)]\\'" (if (string-empty-p after) before after)))
      (if (string-empty-p after) (setq before (concat before " ")) (setq after (concat after " "))))
    (let ((beg (point-marker)))
      (insert before)
      (save-excursion (insert after))
      (cons beg (copy-marker (+ (point) (length after)))))))

(defun voxmacs-code-function (text)
  "The (BEFORE . AFTER) starting a function named TEXT, spoken words."
  (pcase-let* ((`(,language . ,props) (voxmacs-code-language))
               (`(,before . ,after) (or (plist-get props :function)
                                        (user-error "%s has no functions" language)))
               (name (voxmacs-dictate-format (or (plist-get props :naming) "snake") text)))
    (cons (format before name) (format after name))))

(defun voxmacs-code-returns (word)
  "The text typing the type WORD as a function's return type."
  (pcase-let* ((language (voxmacs-code-language))
               (`(,name . ,props) language))
    (format (or (plist-get props :returns) (user-error "%s has no return types" name))
            (voxmacs-code-value :types word language))))

;;;; Snippets

(defun voxmacs-code-snippet (name)
  "The template of snippet NAME in the language at point, or nil."
  (when-let* ((name-props (assoc (voxmacs-languages-name (point)) voxmacs-code-languages)))
    (cdr (assoc name (plist-get (cdr name-props) :snippets)))))

(defun voxmacs-code--indented (text shift)
  "TEXT with the lines after the first indented SHIFT columns more, or
less down to none."
  (let ((lines (split-string text "\n")))
    (mapconcat #'identity
               (cons (car lines)
                     (mapcar (lambda (line)
                               (let ((width (string-width (progn (string-match "\\`[ \t]*" line)
                                                                 (match-string 0 line)))))
                                 (if (string-blank-p line)
                                     ""
                                   (concat (make-string (max 0 (+ width shift)) ?\s)
                                           (substring line (match-end 0))))))
                             (cdr lines)))
               "\n")))

(defun voxmacs-code-expand (template text)
  "Insert TEMPLATE, a yasnippet template, with TEXT at $0, or at the end
without one, and point at its first field.  Defaults and other fields
are left out.  The lines after the first are indented to point's column,
and TEXT's lines keep their place relative to its first, which was at
point."
  (let* ((column (current-column))
         (indent (concat "\n" (make-string column ?\s)))
         (from 0) fields text-end)
    (cl-flet ((put-text ()
                (push (cons most-positive-fixnum (point-marker)) fields)
                (insert (voxmacs-code--indented (or text "") (- (current-column) column)))
                (setq text-end (point-marker))))
      (while (string-match "\\$\\(?:\\([0-9]+\\)\\|{\\([0-9]+\\):[^}]*}\\)" template from)
        (let ((field (string-to-number (or (match-string 1 template) (match-string 2 template))))
              (start (match-beginning 0))
              (end (match-end 0)))
          (insert (string-replace "\n" indent (substring template from start)))
          (if (zerop field) (put-text) (push (cons field (point-marker)) fields))
          (setq from end)))
      (insert (string-replace "\n" indent (substring template from)))
      (unless (assq most-positive-fixnum fields) (put-text)))
    (let ((first (car (sort fields (lambda (a b) (< (car a) (car b)))))))
      (goto-char (cdr first))
      (when (and text (= (car first) most-positive-fixnum)) (goto-char text-end)))))

;;;; Languages

(voxmacs-define-language "python"
  :operators '(("equals" . " = ") ("plus equals" . " += ") ("minus equals" . " -= ")
               ("times equals" . " *= ") ("divide equals" . " /= ") ("mod equals" . " %= ")
               ("increment" . " += 1") ("decrement" . " -= 1")
               ("plus" . " + ") ("minus" . " - ") ("times" . " * ") ("divide" . " / ")
               ("floor divide" . " // ") ("mod" . " % ") ("power" . " ** ")
               ("and" . " and ") ("or" . " or ") ("not" . "not ")
               ("bit and" . " & ") ("bit or" . " | ") ("bit ex or" . " ^ ") ("bit not" . "~")
               ("left shift" . " << ") ("right shift" . " >> ")
               ("lambda" . ("lambda " . ": ")) ("subscript" . ("[" . "]")))
  :comparisons '(("equal" . " == ") ("not equal" . " != ") ("greater" . " > ") ("less" . " < ")
                 ("greater or equal" . " >= ") ("less or equal" . " <= ")
                 ("in" . " in ") ("not in" . " not in ") ("none" . " is None") ("not none" . " is not None"))
  :keywords '(("and" . " and ") ("as" . " as ") ("assert" . "assert ") ("asynchronous" . "async ")
              ("a wait" . "await ") ("break" . "break") ("case" . "case ") ("class" . "class ")
              ("continue" . "continue") ("deaf" . "def ") ("delete" . "del ") ("else when" . "elif ")
              ("else" . "else") ("except" . "except ") ("false" . "False") ("finally" . "finally")
              ("for" . "for ") ("from" . "from ") ("global" . "global ") ("if" . "if ")
              ("import" . "import ") ("is" . " is ") ("lambda" . "lambda ")
              ("match" . "match ") ("none" . "None") ("non local" . "nonlocal ") ("not" . "not ")
              ("or" . " or ") ("pass" . "pass") ("raise" . "raise ") ("return" . "return ")
              ("true" . "True") ("try" . "try") ("while" . "while ") ("with" . "with ")
              ("yield" . "yield "))
  :types '(("any" . "Any") ("boolean" . "bool") ("byte array" . "bytearray") ("bytes" . "bytes")
           ("callable" . "Callable") ("complex" . "complex") ("dictionary" . "dict")
           ("float" . "float") ("frozen set" . "frozenset") ("integer" . "int")
           ("iterable" . "Iterable") ("list" . "list") ("no return" . "NoReturn") ("none" . "None")
           ("object" . "object") ("sequence" . "Sequence") ("set" . "set") ("string" . "str")
           ("tuple" . "tuple") ("union" . "Union"))
  :returns " -> %s"
  :function '("def %s(" . "):")
  :naming "snake"
  :snippets '(("if" . "if ${1:condition}:\n    $0")
              ("else when" . "elif ${1:condition}:\n    $0")
              ("else" . "else:\n    $0")
              ("for" . "for ${1:item} in ${2:items}:\n    $0")
              ("while" . "while ${1:condition}:\n    $0")
              ("try" . "try:\n    $0\nexcept ${1:Exception}:\n    ")
              ("with" . "with ${1:value} as ${2:name}:\n    $0")
              ("class" . "class ${1:Name}:\n    $0")
              ("from import" . "from ${1:module} import $0")
              ("match" . "match ${1:value}:\n    case ${2:pattern}:\n        $0")
              ("main" . "if __name__ == \"__main__\":\n    $0")))

(voxmacs-define-language "elisp"
  :operators '(("equals" . ("(setq " . ")")) ("plus equals" . ("(cl-incf " . ")"))
               ("minus equals" . ("(cl-decf " . ")")) ("increment" . ("(cl-incf " . ")"))
               ("decrement" . ("(cl-decf " . ")")) ("plus" . ("(+ " . ")")) ("minus" . ("(- " . ")"))
               ("times" . ("(* " . ")")) ("divide" . ("(/ " . ")")) ("mod" . ("(mod " . ")"))
               ("power" . ("(expt " . ")")) ("and" . ("(and " . ")")) ("or" . ("(or " . ")"))
               ("not" . ("(not " . ")")) ("bit and" . ("(logand " . ")")) ("bit or" . ("(logior " . ")"))
               ("bit ex or" . ("(logxor " . ")")) ("bit not" . ("(lognot " . ")"))
               ("left shift" . ("(ash " . ")")) ("lambda" . ("(lambda (" . "))"))
               ("subscript" . ("(aref " . ")")))
  :comparisons '(("equal" . ("(equal " . ")")) ("not equal" . ("(not (equal " . "))"))
                 ("greater" . ("(> " . ")")) ("less" . ("(< " . ")"))
                 ("greater or equal" . ("(>= " . ")")) ("less or equal" . ("(<= " . ")"))
                 ("in" . ("(member " . ")")) ("not in" . ("(not (member " . "))"))
                 ("none" . ("(null " . ")")))
  :keywords '(("and" . ("(and " . ")")) ("or" . ("(or " . ")")) ("not" . ("(not " . ")"))
              ("if" . ("(if " . ")")) ("when" . ("(when " . ")")) ("unless" . ("(unless " . ")"))
              ("while" . ("(while " . ")")) ("cond" . ("(cond (" . "))"))
              ("let" . ("(let ((" . "))")) ("let star" . ("(let* ((" . "))"))
              ("prog n" . ("(progn " . ")")) ("lambda" . ("(lambda (" . "))"))
              ("defvar" . ("(defvar " . ")")) ("require" . ("(require '" . ")"))
              ("true" . "t") ("false" . "nil") ("none" . "nil"))
  :function '("(defun %s (" . "))")
  :naming "dash"
  :snippets '(("if" . "(if ${1:condition}\n    $2\n  $0)")
              ("when" . "(when ${1:condition}\n  $0)")
              ("unless" . "(unless ${1:condition}\n  $0)")
              ("while" . "(while ${1:condition}\n  $0)")
              ("for" . "(dolist (${1:item} ${2:list})\n  $0)")
              ("let" . "(let ((${1:name} ${2:value}))\n  $0)")
              ("cond" . "(cond\n (${1:condition} $0))")
              ("try" . "(condition-case ${1:err}\n    $0\n  (error $2))")))

(provide 'voxmacs-code)
;;; voxmacs-code.el ends here
