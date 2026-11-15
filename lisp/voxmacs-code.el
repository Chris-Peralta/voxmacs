;;; voxmacs-code.el --- Code in the language at point -*- lexical-binding: t -*-

;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:

;; "math plus", "is equal", "put return", "type integer", "returns
;; string", "funky get user" and the shipped snippets type code in the
;; language at point: the buffer's, a code block's or the forced one.
;; Each language is a table of `voxmacs-define-language', shipped in
;; voxmacs-code-languages.el.  The words of every language are heard
;; everywhere, so a change of language changes no vocabulary, and a word
;; the language lacks refuses.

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
  :extends      a language whose properties this one has too, unless
                it gives its own
What a word types is a string, or (BEFORE . AFTER) with point left
between.  Defining a language again adds to it: its words join those it
has, replacing any of the same name, and other properties replace
theirs.  The words reach their slots, so a new word is heard at once."
  (setq voxmacs-code--words nil)
  (setf (alist-get language voxmacs-code-languages nil nil #'equal)
        (voxmacs-code--merge (cdr (assoc language voxmacs-code-languages)) properties)))

(defun voxmacs-code--merge (props additions)
  "PROPS with the properties ADDITIONS gives: word alists joined, an
added word replacing one of the same name, and other properties
replaced."
  (let ((props (copy-sequence props)))
    (while additions
      (let ((key (pop additions)) (value (pop additions)))
        (setq props (plist-put props key
                               (if (memq key voxmacs-code--word-properties)
                                   (append value (seq-remove (lambda (e) (assoc (car e) value))
                                                             (plist-get props key)))
                                 value)))))
    props))

(defun voxmacs-code--properties (language)
  "The properties of LANGUAGE, with those of the languages it extends."
  (when-let* ((props (cdr (assoc language voxmacs-code-languages))))
    (if-let* ((parent (plist-get props :extends)))
        (voxmacs-code--merge (voxmacs-code--properties parent) props)
      props)))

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
    (if (assoc name voxmacs-code-languages)
        (cons name (voxmacs-code--properties name))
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
  (cdr (assoc name (plist-get (voxmacs-code--properties (voxmacs-languages-name (point))) :snippets))))

(defun voxmacs-code--blank (columns tabs)
  "Whitespace COLUMNS wide, in TABS when non-nil."
  (if tabs
      (concat (make-string (/ columns tab-width) ?\t) (make-string (% columns tab-width) ?\s))
    (make-string columns ?\s)))

(defun voxmacs-code--indented (text shift tabs)
  "TEXT with the lines after the first indented SHIFT columns more, or
less down to none, in TABS when non-nil."
  (let ((lines (split-string text "\n")))
    (mapconcat #'identity
               (cons (car lines)
                     (mapcar (lambda (line)
                               (let ((width (string-width (progn (string-match "\\`[ \t]*" line)
                                                                 (match-string 0 line)))))
                                 (if (string-blank-p line)
                                     ""
                                   (concat (voxmacs-code--blank (max 0 (+ width shift)) tabs)
                                           (substring line (match-end 0))))))
                             (cdr lines)))
               "\n")))

(defun voxmacs-code-expand (template text)
  "Insert TEMPLATE, a yasnippet template, with TEXT at $0, or at the end
without one, and point at its first field.  Defaults and other fields
are left out.  The lines after the first are indented to point's column,
and TEXT's lines keep their place relative to its first, which was at
point.  Lines indent with tabs when TEMPLATE's do."
  (let* ((column (current-column))
         (tabs (string-search "\n\t" template))
         (indent (concat "\n" (voxmacs-code--blank column tabs)))
         (from 0) fields text-end)
    (cl-flet ((put-text ()
                (push (cons most-positive-fixnum (point-marker)) fields)
                (insert (voxmacs-code--indented (or text "") (- (current-column) column) tabs))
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

;;;; Snippet tables

(defun voxmacs-code--blocks (indent &rest heads)
  "Snippets from HEADS, (NAME . HEAD), each HEAD followed by a block in
braces whose body is indented by INDENT."
  (mapcar (pcase-lambda (`(,name . ,head)) (cons name (format "%s {\n%s$0\n}" head indent))) heads))

(provide 'voxmacs-code)
;;; voxmacs-code.el ends here
