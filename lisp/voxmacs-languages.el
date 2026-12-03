;;; voxmacs-languages.el --- Code in another language than the buffer's -*- lexical-binding: t -*-

;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:

;; Code scopes need the code's own major mode.  Org source blocks,
;; Markdown code blocks and buffers under "force <language>" hold code
;; their buffer's mode cannot parse, so scopes there are found in a
;; hidden copy of the code in its language's mode.

;;; Code:

(require 'seq)
(require 'subr-x)
(require 'treesit)

(declare-function org-src-get-lang-mode "org-src" (lang))
(declare-function markdown-get-lang-mode "markdown-mode" (lang))

(defvar-local voxmacs-language nil
  "Language forced in this buffer by \"force <language>\", a name as Org
source blocks use, such as \"python\".  nil follows the major mode.")

(defconst voxmacs-languages--modes
  '(("python" python python-ts-mode python-mode)
    ("json" json json-ts-mode js-json-mode)
    ("js" javascript js-ts-mode js-mode)
    ("typescript" typescript typescript-ts-mode)
    ("tsx" tsx tsx-ts-mode)
    ("rust" rust rust-ts-mode rust-mode)
    ("go" go go-ts-mode go-mode)
    ("php" php php-ts-mode php-mode)
    ("c" c c-ts-mode c-mode)
    ("cpp" cpp c++-ts-mode c++-mode)
    ("csharp" c-sharp csharp-ts-mode csharp-mode)
    ("java" java java-ts-mode java-mode)
    ("ruby" ruby ruby-ts-mode ruby-mode)
    ("lua" lua lua-ts-mode lua-mode)
    ("sh" bash bash-ts-mode sh-mode)
    ("css" css css-ts-mode css-mode)
    ("html" html html-ts-mode mhtml-mode html-mode)
    ("yaml" yaml yaml-ts-mode yaml-mode)
    ("markdown" markdown markdown-ts-mode markdown-mode)
    ("kotlin" kotlin kotlin-ts-mode kotlin-mode)
    ("scala" scala scala-ts-mode scala-mode)
    ("elixir" elixir elixir-ts-mode elixir-mode)
    ("r" nil ess-r-mode)
    ("sql" nil sql-mode)
    ("elisp" nil emacs-lisp-mode))
  "Language name, tree-sitter grammar, tree-sitter mode, then other modes.
A language whose mode derives from another's comes first.")

(defconst voxmacs-languages--aliases
  '(("javascript" . "js") ("ts" . "typescript") ("c++" . "cpp") ("cs" . "csharp")
    ("bash" . "sh") ("shell" . "sh") ("zsh" . "sh") ("py" . "python")
    ("emacs-lisp" . "elisp") ("md" . "markdown") ("yml" . "yaml")))

(defun voxmacs-languages-mode (name)
  "Major mode for language NAME: its tree-sitter mode when the grammar is
installed, else the first other mode defined, or nil."
  (let* ((name (downcase name))
         (name (or (cdr (assoc name voxmacs-languages--aliases)) name))
         (entry (or (assoc name voxmacs-languages--modes)
                    (list name (intern name) (intern (concat name "-ts-mode")) (intern (concat name "-mode")))))
         (grammar (nth 1 entry)))
    (seq-find (lambda (mode)
                (and (fboundp mode)
                     (or (not (string-suffix-p "-ts-mode" (symbol-name mode)))
                         (and grammar (treesit-available-p) (treesit-language-available-p grammar)))))
              (nthcdr 2 entry))))

;;;; Code blocks

(defun voxmacs-languages-name (pos)
  "The language at POS, a name such as \"python\": the forced one, a code
block's or the major mode's, or nil."
  (if-let* ((name (or voxmacs-language (nth 2 (voxmacs-languages-block-at pos)))))
      (let ((name (downcase name)))
        (or (cdr (assoc name voxmacs-languages--aliases)) name))
    (car (seq-find (lambda (e) (seq-some #'derived-mode-p (nthcdr 2 e))) voxmacs-languages--modes))))

(defun voxmacs-languages-block-mode (name)
  "Major mode for code blocks in language NAME, from `org-src-lang-modes'
or `markdown-code-lang-modes' first.  A mode with a tree-sitter variant
becomes it when the grammar is installed."
  (let ((mode (cond ((and (derived-mode-p 'org-mode) (fboundp 'org-src-get-lang-mode))
                     (org-src-get-lang-mode name))
                    ((fboundp 'markdown-get-lang-mode) (markdown-get-lang-mode name)))))
    (cond ((not (fboundp mode)) (voxmacs-languages-mode name))
          ((when-let* ((entry (seq-find (lambda (e) (memq mode (nthcdr 2 e))) voxmacs-languages--modes)))
             (voxmacs-languages-mode (car entry))))
          (t mode))))

(defvar-local voxmacs-languages--blocks-cache nil
  "(TICK . BLOCKS) for `voxmacs-languages--blocks'.")

(defun voxmacs-languages--markdown-p ()
  (string-match-p "\\`\\(gfm\\|markdown\\)" (symbol-name major-mode)))

(defun voxmacs-languages--blocks ()
  "Code blocks with a language in this Org or Markdown buffer, as
\(BEG END LANGUAGE) around their contents."
  (let ((tick (buffer-chars-modified-tick)))
    (unless (eql (car voxmacs-languages--blocks-cache) tick)
      (setq voxmacs-languages--blocks-cache
            (cons tick (cond ((derived-mode-p 'org-mode) (voxmacs-languages--org-blocks))
                             ((voxmacs-languages--markdown-p) (voxmacs-languages--markdown-blocks))))))
    (cdr voxmacs-languages--blocks-cache)))

(defun voxmacs-languages--org-blocks ()
  (let ((case-fold-search t) out)
    (save-excursion
      (goto-char (point-min))
      (while (re-search-forward "^[ \t]*#\\+begin_src[ \t]+\\([^ \t\n]+\\)" nil t)
        (let ((language (match-string-no-properties 1))
              (beg (min (point-max) (1+ (line-end-position)))))
          (when (re-search-forward "^[ \t]*#\\+end_src" nil t)
            (push (list beg (line-beginning-position) language) out)))))
    (nreverse out)))

(defun voxmacs-languages--markdown-blocks ()
  (let (out)
    (save-excursion
      (goto-char (point-min))
      (while (re-search-forward "^[ \t]*\\(```+\\|~~~+\\)[ \t]*{?\\.?\\([^ \t\n{}`]*\\)" nil t)
        (let ((fence (match-string-no-properties 1))
              (language (match-string-no-properties 2))
              (beg (min (point-max) (1+ (line-end-position)))))
          (forward-line 1)
          (when (re-search-forward (concat "^[ \t]*" (regexp-quote fence) (substring fence 0 1) "*[ \t]*$") nil 'move)
            (unless (string-empty-p language)
              (push (list beg (line-beginning-position) language) out))
            (forward-line 1)))))
    (nreverse out)))

(defun voxmacs-languages-block-at (pos)
  "The code block (BEG END LANGUAGE) whose contents hold POS, or nil."
  (seq-find (lambda (b) (and (<= (car b) pos) (<= pos (nth 1 b)))) (voxmacs-languages--blocks)))

;;;; Embedded code

(defun voxmacs-languages-code-p ()
  "Whether this buffer holds code in another language than its mode's."
  (and (or voxmacs-language (voxmacs-languages--blocks)) t))

(defun voxmacs-languages-embedded (pos)
  "(BEG END MODE) of the code around POS that needs another major mode:
the whole buffer under a forced language, or the code block there."
  (if voxmacs-language
      (when-let* ((mode (voxmacs-languages-mode voxmacs-language))
                  ((not (eq mode major-mode))))
        (list (point-min) (point-max) mode))
    (when-let* ((block (voxmacs-languages-block-at pos))
                (mode (voxmacs-languages-block-mode (nth 2 block))))
      (list (car block) (nth 1 block) mode))))

(defun voxmacs-languages-buffer (embedded)
  "A hidden buffer holding the EMBEDDED code in its mode.  Mode hooks do
not run, so that nothing such as a language server starts there."
  (pcase-let ((`(,beg ,end ,mode) embedded))
    (let ((text (buffer-substring-no-properties beg end))
          (buffer (get-buffer-create " *voxmacs-code*")))
      (with-current-buffer buffer
        (unless (eq major-mode mode)
          (let ((inhibit-message t) (message-log-max nil))
            (delay-mode-hooks (funcall mode))))
        (unless (string= text (buffer-string))
          (erase-buffer)
          (insert text)))
      buffer)))

(provide 'voxmacs-languages)
;;; voxmacs-languages.el ends here
