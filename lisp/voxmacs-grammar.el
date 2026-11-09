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
  (expand-file-name "../grammar/vocabulary.json" voxmacs-grammar--lisp-dir)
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

(defun voxmacs-grammar-slots ()
  "Slots as an alist of (NAME-STRING . WORDS)."
  (mapcar (lambda (s)
            (let ((name (symbol-name (car s))))
              (cons name (or (cdr (assoc name voxmacs-grammar--runtime-slots)) (cdr s)))))
          (voxmacs-grammar--get 'slots)))

(defun voxmacs-grammar-templates (vocabulary)
  "Templates of VOCABULARY (a symbol such as `awake'), with <wake> filled in."
  (let ((wake (voxmacs-grammar-wake-phrase)))
    (mapcar (lambda (tm) (string-replace "<wake>" wake tm))
            (voxmacs-grammar--get 'templates vocabulary))))

(defun voxmacs-grammar-letter-char (word)
  "Return the character that letter WORD names."
  (when-let* ((s (alist-get (intern word) (voxmacs-grammar--get 'letters))))
    (string-to-char s)))

(defun voxmacs-grammar-colors ()
  (alist-get "color" (voxmacs-grammar-slots) nil nil #'equal))

(defun voxmacs-grammar-normalize (text)
  (string-join (split-string (downcase text)) " "))

;;;; Template expansion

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

(defun voxmacs-grammar--expand (nodes slots)
  "Expand NODES into a list of (WORDS . BINDINGS)."
  (let ((out (list (cons nil nil))))
    (dolist (node nodes out)
      (let ((alts (pcase node
                    (`(:optional ,inner)
                     (cons (cons nil nil) (voxmacs-grammar--expand inner slots)))
                    (`(:slot ,name)
                     (mapcar (lambda (w) (cons (list w) (list (cons name w))))
                             (alist-get name slots nil nil #'equal)))
                    (`(:word ,w) (list (cons (list w) nil))))))
        (setq out (mapcan (lambda (a)
                            (mapcar (lambda (b)
                                      (cons (append (car a) (car b))
                                            (append (cdr a) (cdr b))))
                                    alts))
                          out))))))

(defun voxmacs-grammar-phrases (slots templates)
  "Hash table from each phrase TEMPLATES can produce to its slot bindings.
A template ending in <text> adds its phrases as (:free . PHRASE) keys:
any words may follow them."
  (let ((table (make-hash-table :test #'equal)))
    (dolist (tm templates table)
      (pcase-let ((`(,nodes . ,rest) (voxmacs-grammar--parse-seq (voxmacs-grammar--tokenize tm))))
        (when rest (error "Unexpected %S in template %S" (car rest) tm))
        (let ((free (equal (car (last nodes)) '(:slot "text"))))
          (dolist (e (voxmacs-grammar--expand (if free (butlast nodes) nodes) slots))
            (let ((phrase (string-join (car e) " ")))
              (puthash (if free (cons :free phrase) phrase) (cdr e) table))))))))

(defun voxmacs-grammar--lookup (text table)
  "Slot bindings for TEXT in TABLE, with free words bound to \"text\", or `none'."
  (let ((bindings (gethash text table 'none))
        (words (split-string text)))
    (cl-loop for i downfrom (1- (length words)) above 0
             while (eq bindings 'none)
             do (let ((prefix (gethash (cons :free (string-join (seq-take words i) " ")) table 'none)))
                  (unless (eq prefix 'none)
                    (setq bindings (cons (cons "text" (string-join (nthcdr i words) " ")) prefix)))))
    bindings))

(defvar voxmacs-grammar--phrase-cache nil)

(defun voxmacs-grammar--table (vocabulary)
  (voxmacs-grammar-vocabulary)
  (let ((key (list (car voxmacs-grammar--cache) vocabulary (voxmacs-grammar-wake-phrase)
                   voxmacs-grammar--runtime-tick)))
    (or (cdr (assoc key voxmacs-grammar--phrase-cache))
        (let ((table (voxmacs-grammar-phrases (voxmacs-grammar-slots)
                                              (voxmacs-grammar-templates vocabulary))))
          (setq voxmacs-grammar--phrase-cache
                (cons (cons key table) (seq-take voxmacs-grammar--phrase-cache 7)))
          table))))

;;;; Parsing

(defun voxmacs-grammar-parse (text vocabulary)
  "Parse TEXT as a complete command in VOCABULARY, or return nil.
The result is (:action A :scope S :color C :letter L) for a hat, or
(:action A :scope S :mark M) for \"this\" or \"that\", with S nil when
no scope was spoken; (:command \"dictate\" :formatter F :text WORDS) for
dictation; (:command \"run\" :name SPOKEN) for an Emacs
command, or (:command NAME) for the other commands, such as \"undo\"."
  (let* ((text (voxmacs-grammar-normalize text))
         (bindings (voxmacs-grammar--lookup text (voxmacs-grammar--table vocabulary))))
    (cond
     ((eq bindings 'none) nil)
     ((assoc "action" bindings)
      (append (list :action (cdr (assoc "action" bindings))
                    :scope (cdr (assoc "scope" bindings)))
              (if (assoc "letter" bindings)
                  (list :color (or (cdr (assoc "color" bindings)) "default")
                        :letter (cdr (assoc "letter" bindings)))
                (list :mark (or (cdr (assoc "mark" bindings)) "this")))))
     ((assoc "text" bindings)
      (list :command "dictate" :formatter (cdr (assoc "formatter" bindings))
            :text (cdr (assoc "text" bindings))))
     ((assoc "emacs" bindings) (list :command "run" :name (cdr (assoc "emacs" bindings))))
     ((equal text (voxmacs-grammar-wake-phrase)) (list :command "wake"))
     (t (when-let* ((cmd (rassoc text (voxmacs-grammar--get 'commands))))
          (list :command (symbol-name (car cmd))))))))

(defun voxmacs-grammar-protocol-vocabulary (vocabulary)
  "Grammar object for a `set_vocabulary' message for VOCABULARY."
  (let ((templates (voxmacs-grammar-templates vocabulary)))
    `((slots . ,(let ((used (seq-filter (lambda (s)
                                          (seq-some (lambda (tm) (string-search (format "<%s>" (car s)) tm))
                                                    templates))
                                        (voxmacs-grammar-slots))))
                  (or (mapcar (lambda (s) (cons (intern (car s)) (vconcat (cdr s)))) used)
                      (make-hash-table))))
      (templates . ,(vconcat templates)))))

(provide 'voxmacs-grammar)
;;; voxmacs-grammar.el ends here
