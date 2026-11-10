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
  (mapcar (lambda (r) (cons (symbol-name (car r)) (cdr r)))
          (alist-get vocabulary (voxmacs-grammar--get 'rules))))

(defun voxmacs-grammar--compile (vocabulary)
  "Parsed templates, rules and slots of VOCABULARY, as a plist."
  (list :templates (mapcar #'voxmacs-grammar--parse-template (voxmacs-grammar-templates vocabulary))
        :rules (mapcar (lambda (r) (cons (car r) (mapcar #'voxmacs-grammar--parse-template (cdr r))))
                       (voxmacs-grammar-rules vocabulary))
        :slots (mapcar (lambda (s) (cons (car s) (mapcar #'split-string (cdr s))))
                       (voxmacs-grammar-slots))))

(defvar voxmacs-grammar--compiled-cache nil)

(defun voxmacs-grammar--compiled (vocabulary)
  (voxmacs-grammar-vocabulary)
  (let ((key (list (car voxmacs-grammar--cache) vocabulary (voxmacs-grammar-wake-phrase)
                   voxmacs-grammar--runtime-tick)))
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
             (dolist (alt alts)
               (voxmacs-grammar--match
                g alt words nil
                (lambda (rest sub) (funcall next rest (cons (cons name (reverse sub)) bindings)))))
           (dolist (entry (cdr (assoc name (plist-get g :slots))))
             (let ((n (length entry)))
               (when (and (> n 0) (equal (seq-take words n) entry))
                 (funcall next (nthcdr n words) (cons (cons name (string-join entry " ")) bindings)))))))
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

(defun voxmacs-grammar--primitive (bindings)
  "Target plist from a primitive rule's BINDINGS."
  (let ((get (lambda (k) (cdr (assoc k bindings)))))
    (append (list :scope (funcall get "scope"))
            (if (funcall get "letter")
                (list :color (or (funcall get "color") "default") :letter (funcall get "letter"))
              (list :mark (or (funcall get "mark") "this")))
            (when-let* ((m (funcall get "modifier"))) (list :modifier m)))))

(defun voxmacs-grammar--span (bindings)
  "Target plist from a span rule's BINDINGS: a primitive, with :end the
primitive after \"past\" for a range."
  (let ((ends (mapcar (lambda (b) (voxmacs-grammar--primitive (cdr b)))
                      (seq-filter (lambda (b) (equal (car b) "primitive")) bindings))))
    (cond
     ((not (assoc "range" bindings)) (car ends))
     ((cdr ends) (append (car ends) (list :end (cadr ends))))
     (t (list :scope nil :mark "this" :end (car ends))))))

(defun voxmacs-grammar--item (bindings)
  "Target plist from an item rule's BINDINGS: a span, or (:every SCOPE
. SPAN) for each instance of SCOPE in the span, by default \"this\"."
  (let ((span (if-let* ((b (assoc "span" bindings)))
                  (voxmacs-grammar--span (cdr b))
                (list :scope nil :mark "this"))))
    (if-let* ((scope (cdr (assoc "scope" bindings))))
        (cons :every (cons scope span))
      span)))

(defun voxmacs-grammar--target (binding)
  "Target plist from BINDING, a target or span rule.  A list of several
items is (:items TARGETS)."
  (if (equal (car binding) "span")
      (voxmacs-grammar--span (cdr binding))
    (let ((items (mapcar (lambda (b)
                           (if (equal (car b) "item")
                               (voxmacs-grammar--item (cdr b))
                             (voxmacs-grammar--span (cdr b))))
                         (cdr binding))))
      (if (cdr items) (list :items items) (car items)))))

(defconst voxmacs-grammar--action-slots '("action" "transfer" "exchange"))

(defun voxmacs-grammar-parse (text vocabulary)
  "Parse TEXT as a complete command in VOCABULARY, or return nil.
An action is (:action A :scope S :color C :letter L) for a hat, or
(:action A :scope S :mark M) for \"this\" or \"that\", with S nil when
no scope was spoken; (:action A :items TARGETS) for a list, and
\(:action A :every SCOPE ...) for each SCOPE in a target.  A second
target follows as :position P :destination TARGET, with P nil for
\"swap\".  Dictation is
(:command \"dictate\" :formatter F :text WORDS); an Emacs command
\(:command \"run\" :name SPOKEN); the other commands (:command NAME),
such as \"undo\"."
  (let* ((text (voxmacs-grammar-normalize text))
         (bindings (voxmacs-grammar--bindings text vocabulary))
         (get (lambda (k) (cdr (assoc k bindings)))))
    (cond
     ((eq bindings 'none) nil)
     ((seq-some (lambda (b) (member (car b) voxmacs-grammar--action-slots)) bindings)
      (let ((targets (seq-filter (lambda (b) (member (car b) '("target" "span"))) bindings)))
        (append (list :action (cdr (seq-find (lambda (b) (member (car b) voxmacs-grammar--action-slots))
                                             bindings)))
                (voxmacs-grammar--target (car targets))
                (when (cdr targets)
                  (list :position (funcall get "position")
                        :destination (voxmacs-grammar--target (cadr targets)))))))
     ((funcall get "text")
      (list :command "dictate" :formatter (funcall get "formatter") :text (funcall get "text")))
     ((funcall get "emacs") (list :command "run" :name (funcall get "emacs")))
     ((equal text (voxmacs-grammar-wake-phrase)) (list :command "wake"))
     (t (when-let* ((cmd (rassoc text (voxmacs-grammar--get 'commands))))
          (list :command (symbol-name (car cmd))))))))

(defun voxmacs-grammar-protocol-vocabulary (vocabulary)
  "Grammar object for a `set_vocabulary' message for VOCABULARY."
  (let* ((templates (voxmacs-grammar-templates vocabulary))
         (rules (voxmacs-grammar-rules vocabulary))
         (text (string-join (append templates (mapcan (lambda (r) (copy-sequence (cdr r))) rules)) " "))
         (used (seq-filter (lambda (s) (string-search (format "<%s>" (car s)) text))
                           (voxmacs-grammar-slots))))
    `((slots . ,(or (mapcar (lambda (s) (cons (intern (car s)) (vconcat (cdr s)))) used)
                    (make-hash-table)))
      ,@(when rules
          `((rules . ,(mapcar (lambda (r) (cons (intern (car r)) (vconcat (cdr r)))) rules))))
      (templates . ,(vconcat templates)))))

(provide 'voxmacs-grammar)
;;; voxmacs-grammar.el ends here
