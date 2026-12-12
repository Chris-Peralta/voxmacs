;;; voxmacs-help.el --- What to say, from the definitions -*- lexical-binding: t -*-

;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:

;; `voxmacs-help' lists every action and command, custom ones included,
;; with how to say it after `voxmacs-spoken-forms' and the first
;; sentence of its documentation.

;;; Code:

(require 'help-mode)
(require 'voxmacs-act)
(require 'voxmacs-dictate)
(require 'voxmacs-snippets)
(require 'voxmacs-words)

(defun voxmacs-help-summary (command)
  "The first sentence of COMMAND's documentation, on one line."
  (let ((doc (string-replace "\n" " " (car (split-string (or (documentation command t) "") "\n\n")))))
    (if (string-match "\\`.*?\\.\\( \\|\\'\\)" doc) (string-trim (match-string 0 doc)) doc)))

(defun voxmacs-help-entries (registry)
  "REGISTRY's entries in definition order, as (NAME SAYINGS COMMAND)."
  (mapcar (pcase-lambda (`(,name . ,props))
            (list name (or (voxmacs-grammar-sayings name) (list name)) (plist-get props :command)))
          (reverse (symbol-value registry))))

(defun voxmacs-help--section (title registry &optional filter)
  "Insert REGISTRY's entries under TITLE, only those with a saying
containing FILTER when it is non-nil."
  (insert (propertize title 'face 'help-for-help-header) "\n\n")
  (pcase-dolist (`(,_ ,sayings ,command) (voxmacs-help-entries registry))
    (when (or (not filter) (seq-some (lambda (s) (string-search filter s)) sayings))
      (dolist (saying sayings)
        (insert "  " saying "\n"))
      (insert "      ")
      (insert-text-button (symbol-name command) 'type 'help-function 'help-args (list command))
      (insert "  " (voxmacs-help-summary command) "\n"))))

(defun voxmacs-help-sayings (function &optional no-run)
  "What to say to call FUNCTION: the actions and commands that are it or
call it, and \"run\" for a command unless NO-RUN."
  (append
   (mapcan (pcase-lambda (`(,name . ,props))
             (when (memq function (list (plist-get props :command) (plist-get props :calls)))
               (copy-sequence (or (voxmacs-grammar-sayings name) (list name)))))
           (append (reverse voxmacs--actions) (reverse voxmacs--commands)))
   (when-let* (((not no-run))
               ((commandp function))
               (spoken (voxmacs-commands--spoken (symbol-name function)))
               ((eq (voxmacs-commands-lookup spoken) function)))
     (list (concat (voxmacs-grammar--spoken "run") " " spoken)))))

(defcustom voxmacs-suggest-sayings nil
  "Non-nil to show, the first time a command is typed, what to say for it,
when an action or command calls it."
  :type 'boolean
  :group 'voxmacs)

(defvar voxmacs-help--suggested nil
  "The commands whose saying was shown.")

(defun voxmacs-help-suggest ()
  "Show what to say for the command just typed, once per command; for
`post-command-hook'."
  (let ((called voxmacs-loop--called))
    (setq voxmacs-loop--called nil)
    (when-let* ((voxmacs-suggest-sayings)
                (command this-command)
                ((symbolp command))
                ((not (eq command called)))
                ((not (get command 'voxmacs-name)))
                ((not (memq command voxmacs-help--suggested)))
                ((not (memq command '(self-insert-command voxmacs-voice-command voxmacs-loop--call
                                                          voxmacs-loop--read)))))
      (push command voxmacs-help--suggested)
      (when-let* ((sayings (voxmacs-help-sayings command t)))
        (message "voxmacs: say %s for %s"
                 (mapconcat (lambda (s) (format "\"%s\"" s)) sayings " or ") command)))))

(defun voxmacs-help-describe-function (function)
  "Say how to call FUNCTION by voice, for `describe-function'."
  (when-let* ((sayings (voxmacs-help-sayings function)))
    (insert "\n  Say: " (mapconcat (lambda (s) (format "\"%s\"" s)) sayings ", ") "\n")))

(defun voxmacs-help--setup-xref (item interactive-p)
  "`help-setup-xref' for *voxmacs help*, which it would leave for *Help*,
so its back and forward buttons work."
  (with-current-buffer (get-buffer-create "*voxmacs help*")
    (unless (derived-mode-p 'help-mode) (help-mode))
    (let ((help-xref-following t))
      (help-setup-xref item interactive-p))))

;;;###autoload
(defun voxmacs-help (&optional filter)
  "List what to say for every action and command, or with FILTER, a
string, those whose sayings contain it."
  (interactive)
  (voxmacs-help--setup-xref (list #'voxmacs-help filter) (called-interactively-p 'interactive))
  (with-help-window "*voxmacs help*"
    (with-current-buffer standard-output
      (insert "Words in <angle brackets> name a list or a rule, such as <target>\n"
              "for a hat or \"this\" and <small> for a number; [brackets] are optional.\n"
              "The last target can also be \"seek\" or \"seek back\" and its text:\n"
              "\"take seek total\".\n"
              "The lists: M-x voxmacs-help-list.\n\n")
      (voxmacs-help--section "Actions" 'voxmacs--actions filter)
      (insert "\n")
      (voxmacs-help--section "Commands" 'voxmacs--commands filter))))

(defun voxmacs-help-search (text)
  "List what to say for the actions and commands said with TEXT."
  (interactive (list (read-string "Search what to say: ")))
  (voxmacs-help (voxmacs-grammar-normalize text)))

(defconst voxmacs-help--code-slots
  '(("operator" . :operators) ("comparison" . :comparisons) ("keyword" . :keywords)
    ("codetype" . :types) ("snippet" . :snippets) ("phrase" . :phrases) ("annotation" . :annotations)
    ("exception" . :exceptions) ("codefunction" . :functions) ("codemethod" . :methods)
    ("library" . :libraries))
  "The slots whose words type code, and their language property.")

(defun voxmacs-help--value (slot word language own)
  "What WORD of SLOT stands for, for the lists, or nil.  Code words stand
for what they type in LANGUAGE, (NAME . PROPERTIES), when non-nil, but
the snippets named in OWN, which `voxmacs-snippet-functions' inserts."
  (pcase slot
    ((or "letter" "symbol")
     (let ((char (voxmacs-words-letter-char word))) (and char (string char))))
    ("formatter" (voxmacs-dictate-format word "hello world"))
    ("pair" (let ((d (voxmacs-scopes-delimiters word))) (concat (car d) (cdr d))))
    ((guard (and language (assoc slot voxmacs-help--code-slots)))
     (let ((typed (cdr (assoc word (plist-get (cdr language)
                                              (cdr (assoc slot voxmacs-help--code-slots)))))))
       (cond ((equal slot "snippet")
              (and typed (not (member word own)) (car (split-string typed "\n"))))
             ((consp typed) (concat (car typed) "|" (cdr typed)))
             (t typed))))))

(defconst voxmacs-help--lists
  '(("alphabet" "letter") ("symbols" "symbol") ("formatters" "formatter")
    ("scopes" "scope" "codescope" "customscope") ("modifiers" "modifier" "range" "slice" "relative" "every" "grand" "last")
    ("marks" "mark" "custommark" "register" "row" "longrow") ("colors" "color") ("shapes" "shape")
    ("pairs" "pair") ("keys" "modkey" "arrow" "specialkey" "fkey")
    ("operators" "operator" "comparison") ("keywords" "keyword" "codetype" "phrase" "annotation" "exception")
    ("functions" "codefunction" "codemethod" "library") ("snippets" "snippet"))
  "The lists `voxmacs-help-list' shows: (NAME SLOT...).")

(defun voxmacs-help-list (name &optional language)
  "List the words of the list NAME, a key of `voxmacs-help--lists', as said
now, with what each stands for; code words with what they type in
LANGUAGE, (NAME . PROPERTIES), or the language at point."
  (interactive (list (completing-read "List: " (mapcar #'car voxmacs-help--lists) nil t)))
  (let* ((slots (cdr (assoc name voxmacs-help--lists)))
         (language (and (seq-some (lambda (slot) (assoc slot voxmacs-help--code-slots)) slots)
                        (or language (ignore-errors (voxmacs-code-language)))))
         (own (and (member "snippet" slots) (voxmacs-snippets--call :names))))
    (voxmacs-help--setup-xref (list #'voxmacs-help-list name language) (called-interactively-p 'interactive))
    (with-help-window "*voxmacs help*"
      (with-current-buffer standard-output
        (insert (propertize (capitalize name) 'face 'help-for-help-header)
                (if language (format " in %s" (car language)) "") "\n\n")
        (dolist (slot slots)
          (dolist (word (cdr (assoc slot (voxmacs-grammar-slots))))
            (let ((value (voxmacs-help--value slot word language own)))
              (insert (format "  %-20s%s\n" (voxmacs-grammar--spoken word) (or value ""))))))))))

(defun voxmacs-help-alphabet ()
  "List the letter words."
  (interactive)
  (voxmacs-help-list "alphabet"))

(defun voxmacs-help-symbols ()
  "List the symbol words."
  (interactive)
  (voxmacs-help-list "symbols"))

(defun voxmacs-help-formatters ()
  "List the formatters, each formatting \"hello world\"."
  (interactive)
  (voxmacs-help-list "formatters"))

(defun voxmacs-help-scopes ()
  "List the scope words."
  (interactive)
  (voxmacs-help-list "scopes"))

(defun voxmacs-help-keys ()
  "List the key words."
  (interactive)
  (voxmacs-help-list "keys"))

(defun voxmacs-help-pairs ()
  "List the paired delimiters."
  (interactive)
  (voxmacs-help-list "pairs"))

(defun voxmacs-help-operators ()
  "List the operators and comparisons, with what each types here."
  (interactive)
  (voxmacs-help-list "operators"))

(defun voxmacs-help-keywords ()
  "List the keywords, types, phrases, annotations and exceptions, with what
each types here."
  (interactive)
  (voxmacs-help-list "keywords"))

(defun voxmacs-help-functions ()
  "List the common functions, methods and libraries, with what each
names here."
  (interactive)
  (voxmacs-help-list "functions"))

(defun voxmacs-help-snippets ()
  "List the snippets, with the first line of each the language here defines."
  (interactive)
  (voxmacs-help-list "snippets"))

(provide 'voxmacs-help)
;;; voxmacs-help.el ends here
