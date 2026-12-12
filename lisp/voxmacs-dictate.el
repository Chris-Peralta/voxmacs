;;; voxmacs-dictate.el --- Dictation formatters -*- lexical-binding: t -*-

;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:

;; "say hello world" inserts "hello world"; "snake get user" inserts
;; "get_user".  The first word names the formatter.  In dictation mode,
;; prose is typed as Talon types it: spoken punctuation, a space between
;; phrases and a capital at the start of a sentence.

;;; Code:

(require 'subr-x)
(require 'voxmacs-grammar)
(require 'voxmacs-actions)

(defvar voxmacs-dictate--formatters nil
  "Alist of (WORD FUNCTION . PROPERTIES), from `voxmacs-define-formatter'.")

(defun voxmacs-define-formatter (word function &rest properties)
  "Make the formatter WORD write dictated text with FUNCTION, which takes
the list of words said and returns the text.  With :prose t in
PROPERTIES, the text is prose: punctuation before it is followed by a
space.  The word is heard at once, in \"WORD <text>\" and \"format WORD
at <target>\"."
  (setq voxmacs-dictate--formatters
        (append (assoc-delete-all word voxmacs-dictate--formatters)
                (list (cons word (cons function properties))))))

(defun voxmacs-dictate-formatters ()
  "The formatter words."
  (mapcar #'car voxmacs-dictate--formatters))

(defun voxmacs-dictate--initial (word)
  (if (string-empty-p word) word (concat (upcase (substring word 0 1)) (substring word 1))))

(defun voxmacs-dictate-format (formatter text)
  "TEXT, words separated by spaces, written the way FORMATTER says."
  (funcall (car (or (cdr (assoc formatter voxmacs-dictate--formatters))
                    (error "Unknown formatter %S" formatter)))
           (split-string text)))

(defun voxmacs-dictate--prose-p (formatter)
  (plist-get (cddr (assoc formatter voxmacs-dictate--formatters)) :prose))

(defun voxmacs-dictate--joiner (separator &optional each)
  "A formatter joining the words with SEPARATOR, each changed by EACH."
  (lambda (words) (mapconcat (or each #'identity) words separator)))

(pcase-dolist (`(,word ,function . ,properties)
               `(("say" ,(voxmacs-dictate--joiner " ") :prose t)
                 ("sentence" ,(lambda (w) (voxmacs-dictate--initial (string-join w " "))) :prose t)
                 ("title" ,(voxmacs-dictate--joiner " " #'voxmacs-dictate--initial) :prose t)
                 ("snake" ,(voxmacs-dictate--joiner "_"))
                 ("dash" ,(voxmacs-dictate--joiner "-"))
                 ("constant" ,(voxmacs-dictate--joiner "_" #'upcase))
                 ("camel" ,(lambda (w) (concat (car w) (mapconcat #'voxmacs-dictate--initial (cdr w) ""))))
                 ("pascal" ,(voxmacs-dictate--joiner "" #'voxmacs-dictate--initial))
                 ("all cap" ,(voxmacs-dictate--joiner " " #'upcase))
                 ("all down" ,(voxmacs-dictate--joiner " " #'downcase))
                 ("dotted" ,(voxmacs-dictate--joiner "."))
                 ("dub string" ,(lambda (w) (format "\"%s\"" (string-join w " "))))
                 ("string" ,(lambda (w) (format "'%s'" (string-join w " "))))
                 ("dunder" ,(voxmacs-dictate--joiner "__"))
                 ("packed" ,(voxmacs-dictate--joiner "::"))
                 ("padded" ,(lambda (w) (format " %s " (string-join w " "))))
                 ("slasher" ,(lambda (w) (concat "/" (string-join w "/"))))
                 ("conga" ,(voxmacs-dictate--joiner "/"))
                 ("smash" ,(voxmacs-dictate--joiner ""))
                 ("trot" ,(lambda (w) (concat (string-join w " ") " ")) :prose t)
                 ("proud" ,(lambda (w) (voxmacs-dictate--initial (string-join w " "))) :prose t)
                 ("leap" ,(lambda (w) (concat (voxmacs-dictate--initial (string-join w " ")) " ")) :prose t)))
  (apply #'voxmacs-define-formatter word function properties))

(defun voxmacs-dictate-delete-selection ()
  "Delete the active region, which typed text replaces."
  (when (use-region-p)
    (delete-region (region-beginning) (region-end))
    (deactivate-mark)))

(defun voxmacs-dictate--joins-p (char prose)
  "Whether CHAR needs a space between it and inserted text."
  (and char
       (or (memq (char-syntax char) '(?w ?_))
           (and prose (memq char '(?. ?, ?\; ?: ?! ??))))))

(defun voxmacs-dictate-insert (formatter text)
  "Insert TEXT formatted by FORMATTER at point, replacing an active region.
Add a space where it would run into a neighboring word.  Return markers
around the inserted text."
  (voxmacs-dictate-delete-selection)
  (let ((prose (voxmacs-dictate--prose-p formatter)))
    (when (voxmacs-dictate--joins-p (char-before) prose) (insert " "))
    (let ((beg (point-marker)))
      (insert (voxmacs-dictate-format formatter text))
      (when prose (voxmacs-dictate--fill))
      (prog1 (cons beg (point-marker))
        (when (voxmacs-dictate--joins-p (char-after) nil)
          (save-excursion (insert " ")))))))

;;;; Saved data

(defun voxmacs-read-saved (file)
  "The Lisp value saved in FILE, or nil when it is missing or empty."
  (when (file-readable-p file)
    (with-temp-buffer
      (insert-file-contents file)
      (unless (zerop (buffer-size)) (read (current-buffer))))))

(defun voxmacs-write-saved (file value)
  "Save VALUE in FILE, readable by `voxmacs-read-saved'."
  (with-temp-file file
    (let ((print-length nil) (print-level nil))
      (prin1 value (current-buffer)))))

;;;; Prose

(defcustom voxmacs-replacements-file (locate-user-emacs-file "voxmacs-replacements.eld")
  "File holding the words dictation replaces, as (SPOKEN . WRITTEN)."
  :type 'file
  :group 'voxmacs)

(defvar voxmacs-dictate--replacements 'unread
  "Replacements read from `voxmacs-replacements-file'.")

(defun voxmacs-dictate-replacements ()
  (when (eq voxmacs-dictate--replacements 'unread)
    (setq voxmacs-dictate--replacements (voxmacs-read-saved voxmacs-replacements-file)))
  voxmacs-dictate--replacements)

(defun voxmacs-dictate-add-replacement (spoken written)
  "Type WRITTEN wherever dictation hears SPOKEN, from now on."
  (let ((all (voxmacs-dictate-replacements)))
    (setf (alist-get (voxmacs-grammar-normalize spoken) all nil nil #'equal) written)
    (setq voxmacs-dictate--replacements all)
    (voxmacs-write-saved voxmacs-replacements-file all)))

(defun voxmacs-dictate--replace (text)
  "TEXT, spoken words, with the replacements applied, longest first."
  (dolist (r (sort (copy-sequence (voxmacs-dictate-replacements))
                   (lambda (a b) (> (length (car a)) (length (car b)))))
             text)
    (setq text (replace-regexp-in-string (concat "\\b" (regexp-quote (car r)) "\\b")
                                         (cdr r) text t t))))

(defconst voxmacs-dictate--no-space-before "\n .,!?;:-/%)]}"
  "Characters that join the text before them, as in Talon.")

(defconst voxmacs-dictate--no-space-after "\n -/#@([{"
  "Characters that join the text after them.")

(defvar voxmacs-dictate-next nil
  "How the next phrase starts: \"cap\", \"no cap\" or \"no space\", as said
alone before it.")

(defun voxmacs-dictate--forget-next ()
  (setq voxmacs-dictate-next nil))

(add-hook 'voxmacs-speech-mode-change-hook #'voxmacs-dictate--forget-next)

(defcustom voxmacs-punctuation
  '(("comma" . ",") ("period" . ".") ("full stop" . ".") ("question mark" . "?")
    ("exclamation mark" . "!") ("exclamation point" . "!") ("colon" . ":") ("semicolon" . ";")
    ("new line" . "\n") ("new paragraph" . "\n\n"))
  "Words dictation types as punctuation."
  :type '(alist :key-type string :value-type string)
  :group 'voxmacs)

(defun voxmacs-dictate--tokens (text)
  "TEXT's words as pieces to type: words, punctuation, and the symbols
`cap', `no-cap' and `no-space' for the piece after them."
  (let ((words (split-string text))
        (punctuation voxmacs-punctuation)
        out)
    (while words
      (let* ((two (when (cdr words) (concat (car words) " " (cadr words))))
             (hit2 (and two (or (cdr (assoc two punctuation))
                                (cdr (assoc two '(("no cap" . no-cap) ("no space" . no-space)))))))
             (hit1 (or (cdr (assoc (car words) punctuation))
                       (and (equal (car words) "capital") 'cap))))
        (cond (hit2 (push hit2 out) (setq words (cddr words)))
              (hit1 (push hit1 out) (setq words (cdr words)))
              (t (push (car words) out) (setq words (cdr words))))))
    (nreverse out)))

(defun voxmacs-dictate--sentence-start-p (before)
  "Whether text after BEFORE starts a sentence."
  (let ((trimmed (string-trim-right before)))
    (or (string-empty-p trimmed)
        (memq (aref trimmed (1- (length trimmed))) '(?. ?! ??))
        (string-search "\n\n" (substring before (length trimmed))))))

(defun voxmacs-dictate--capitalize (word)
  (if (string-empty-p word) word (concat (upcase (substring word 0 1)) (substring word 1))))

(defun voxmacs-dictate-prose-string (text before &optional raw)
  "TEXT, spoken prose, as it is typed after BEFORE, the text before point.
With RAW, TEXT is typed as it is, spaced but not changed."
  (let ((pieces (if raw (list text) (voxmacs-dictate--tokens (voxmacs-dictate--replace text))))
        (flags (pcase voxmacs-dictate-next ("cap" '(cap)) ("no cap" '(no-cap)) ("no space" '(no-space))))
        (out ""))
    (dolist (p pieces)
      (if (symbolp p)
          (push p flags)
        (let* ((sofar (concat before out))
               (prev (unless (string-empty-p sofar) (aref sofar (1- (length sofar)))))
               (word (cond (raw p)
                           ((member p '("i" "i'm" "i'll" "i've" "i'd")) (voxmacs-dictate--capitalize p))
                           (t p))))
          (unless raw
            (cond ((memq 'cap flags) (setq word (voxmacs-dictate--capitalize word)))
                  ((memq 'no-cap flags))
                  ((voxmacs-dictate--sentence-start-p sofar) (setq word (voxmacs-dictate--capitalize word)))))
          (when (and prev (not (memq 'no-space flags))
                     (not (string-search (string prev) voxmacs-dictate--no-space-after))
                     (not (string-search (substring word 0 1) voxmacs-dictate--no-space-before)))
            (setq out (concat out " ")))
          (setq out (concat out word) flags nil))))
    out))

(defun voxmacs-dictate-prose (text &optional raw)
  "Insert TEXT, spoken prose, at point, replacing an active region, the
way `voxmacs-dictate-prose-string' types it.  Return markers around it,
without the space before it."
  (voxmacs-dictate-delete-selection)
  (let* ((typed (voxmacs-dictate-prose-string
                 text (buffer-substring-no-properties (max (point-min) (- (point) 200)) (point)) raw))
         (start (+ (point) (if (string-prefix-p " " typed) 1 0))))
    (setq voxmacs-dictate-next nil)
    (insert typed)
    (prog1 (cons (copy-marker start) (point-marker))
      (voxmacs-dictate--fill))))

(defun voxmacs-dictate--fill ()
  "Break the line as typing a space at point would."
  (when auto-fill-function (funcall auto-fill-function)))

(defun voxmacs-dictate-unformat (text)
  "TEXT split back into lower-case words: \"getUserName\" and
\"get_user-name\" are \"get user name\"."
  (let ((case-fold-search nil))
    (downcase (string-join (split-string (replace-regexp-in-string "\\([[:lower:][:digit:]]\\)\\([[:upper:]]\\)" "\\1 \\2" text)
                                         "[^[:alnum:]']+" t)
                           " "))))

(provide 'voxmacs-dictate)
;;; voxmacs-dictate.el ends here
