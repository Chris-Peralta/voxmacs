;;; voxmacs-words.el --- What Tome's words stand for -*- lexical-binding: t -*-

;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:

;; Tables of what Tome's symbol, typed, language and plural words
;; stand for, and the characters its letter, digit and symbol words
;; name.

;;; Code:

(require 'voxmacs-grammar)
(require 'voxmacs-vocabulary)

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

(defconst voxmacs-words-plurals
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

(defun voxmacs-words-letter-char (word)
  "Return the character that grapheme WORD (a letter, digit or symbol
word) names, or nil for \"special\"."
  (if-let* ((s (or (alist-get (intern word) (voxmacs-grammar--get 'letters))
                   (cdr (assoc word voxmacs-symbols)))))
      (string-to-char s)
    (when-let* ((n (alist-get (intern word) (voxmacs-grammar--get 'numbers))))
      (when (< n 10) (+ ?0 n)))))

(defun voxmacs-words-graphemes ()
  "Characters that have a grapheme word."
  (delq nil (mapcar #'voxmacs-words-letter-char
                    (append (voxmacs-grammar--get 'slots 'letter) (mapcar #'car voxmacs-symbols)
                            (voxmacs-grammar--get 'slots 'zero) (voxmacs-grammar--get 'slots 'unit)))))

(defun voxmacs-words-language (spoken)
  "The language name, as Org source blocks use, that SPOKEN names."
  (cdr (assoc spoken voxmacs-language-names)))

(provide 'voxmacs-words)
;;; voxmacs-words.el ends here
