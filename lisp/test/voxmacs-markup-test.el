;;; voxmacs-markup-test.el --- Markup scopes, embedded code, forced languages -*- lexical-binding: t -*-

(require 'voxmacs-test-helpers)

(defmacro voxmacs-test-in-mode (mode text pos &rest body)
  "As `voxmacs-test-at', in major MODE."
  (declare (indent 3))
  `(voxmacs-test-at ,text ,pos
     (let ((pt (point))) (delay-mode-hooks (funcall ,mode)) (goto-char pt))
     ,@body))

;;;; Sections

(defconst voxmacs-test--org "* One\nintro\n** Sub\nbravo here\n* Two\nend\n")

(ert-deftest voxmacs-org-sections ()
  (voxmacs-test-in-mode #'org-mode voxmacs-test--org "bravo"
    (should (equal (voxmacs-test-taken "take section") '("** Sub\nbravo here")))
    (should (equal (voxmacs-test-taken "take grand section") '("* One\nintro\n** Sub\nbravo here")))
    (should (equal (voxmacs-test-taken "take every section") '("** Sub\nbravo here"))))
  (voxmacs-test-in-mode #'org-mode voxmacs-test--org "intro"
    (should (equal (voxmacs-test-taken "take every section") '("* One\nintro\n** Sub\nbravo here" "* Two\nend")))
    (should (equal (voxmacs-test-taken "take next section") '("* Two\nend"))))
  (voxmacs-test-in-mode #'org-mode "* One\nintro\n\n* Two\nend\n" "\n* Two"
    (should (equal (voxmacs-test-taken "take section") '("* One\nintro")))
    (goto-char (point-max))
    (should (equal (voxmacs-test-taken "take section") '("* Two\nend")))))

(defconst voxmacs-test--latex
  "\\documentclass{article}
\\begin{document}
\\section{One}
alpha \\emph{word} here
\\subsection{Sub}
\\begin{itemize}
\\item bravo
\\end{itemize}
\\section{Two}
end
\\end{document}
")

(ert-deftest voxmacs-latex-scopes ()
  (voxmacs-test-in-mode #'latex-mode voxmacs-test--latex "bravo"
    (should (equal (voxmacs-test-taken "take sub section")
                   '("\\subsection{Sub}\n\\begin{itemize}\n\\item bravo\n\\end{itemize}")))
    (should (equal (voxmacs-test-taken "take section")
                   '("\\section{One}\nalpha \\emph{word} here\n\\subsection{Sub}\n\\begin{itemize}\n\\item bravo\n\\end{itemize}")))
    (should (equal (voxmacs-test-taken "take environment") '("\\begin{itemize}\n\\item bravo\n\\end{itemize}")))
    (should (string-prefix-p "\\begin{document}" (car (voxmacs-test-taken "take grand environment"))))
    (should (equal (voxmacs-test-taken "take chapter") (list (point)))))
  (voxmacs-test-in-mode #'latex-mode voxmacs-test--latex "word"
    (should (equal (voxmacs-test-taken "take command") '("\\emph{word}")))
    (should (equal (length (voxmacs-test-taken "take every section")) 2))
    (should (equal (cadr (voxmacs-test-taken "take every section")) "\\section{Two}\nend"))))

;;;; Elements and tags

(defconst voxmacs-test--html "<ul>\n  <li class=\"x\">alpha</li>\n  <li>bravo<br/></li>\n</ul>\n")

(ert-deftest voxmacs-elements-and-tags ()
  (voxmacs-test-in-mode #'html-mode voxmacs-test--html "alpha"
    (should (eq (voxmacs-awake-vocabulary) 'awake))
    (should (equal (voxmacs-test-taken "take element") '("<li class=\"x\">alpha</li>")))
    (should (equal (voxmacs-test-taken "take start tag") '("<li class=\"x\">")))
    (should (equal (voxmacs-test-taken "take end tag") '("</li>")))
    (should (equal (voxmacs-test-taken "take every element") '("<li class=\"x\">alpha</li>" "<li>bravo<br/></li>")))
    (should (string-prefix-p "<ul>" (car (voxmacs-test-taken "take grand element"))))
    (should (equal (voxmacs-test-buffer-after "chuck tags")
                   "<ul>\n  alpha\n  <li>bravo<br/></li>\n</ul>\n"))))

;;;; Cells, paint, trim

(ert-deftest voxmacs-notebook-cells ()
  (voxmacs-test-in-mode #'python-mode "x = 1\n# %%\nalpha = 2\n\n# %% second\nbravo = 3\n" "alpha"
    (should (equal (voxmacs-test-taken "take code cell") '("# %%\nalpha = 2")))
    (should (equal (voxmacs-test-taken "take every code cell") '("x = 1" "# %%\nalpha = 2" "# %% second\nbravo = 3")))))

(ert-deftest voxmacs-left-and-right-paint-and-trim ()
  (voxmacs-test-at "one foo.bar-baz ( alpha ) two\n" "-baz"
    (should (equal (voxmacs-test-taken "take left paint") '("foo.bar")))
    (should (equal (voxmacs-test-taken "take right paint") '("-baz")))
    (should (equal (voxmacs-test-taken "take trim inside round air") '("alpha")))))

;;;; Place

(ert-deftest voxmacs-place-sets-where-instances-are-found ()
  (voxmacs-test-at "alpha one alpha (bravo two alpha) alpha\n" "one"
    (voxmacs-test-from-timer "place round blue bomb")
    (should (equal (voxmacs-test-taken "take every instance air") '("alpha")))
    (should (equal (length (voxmacs-test-taken "take every instance air")) 4))
    (voxmacs-test-from-timer "place blue bomb" "take next instance air")
    (should (equal (region-beginning) (1+ (string-search "alpha)" (buffer-string)))))
    (voxmacs-test-from-timer "take next instance air")
    (should (equal (region-beginning) (1+ (string-search "alpha (" (buffer-string)))))))

;;;; Code in another language

(ert-deftest voxmacs-org-source-blocks-use-their-language ()
  (skip-unless (treesit-language-available-p 'python))
  (voxmacs-test-in-mode #'org-mode "* Notes\nalpha\n#+begin_src python\ndef put(item):\n    return item\n#+end_src\n" "return"
    (should (eq (voxmacs-awake-vocabulary) 'code))
    (should (equal (voxmacs-test-taken "take funk") '("def put(item):\n    return item")))
    (should (equal (voxmacs-test-taken "take funk name") '("put")))
    (should (equal (voxmacs-test-taken "take every identifier") '("put" "item" "item")))
    (goto-char (point-min))
    (should (equal (voxmacs-test-taken "take funk") (list (point))))))

(ert-deftest voxmacs-org-source-blocks-follow-org-src-lang-modes ()
  (skip-unless (treesit-language-available-p 'python))
  (let ((org-src-lang-modes '(("snake" . python) ("lispy" . emacs-lisp))))
    (voxmacs-test-in-mode #'org-mode "#+begin_src snake\ndef put(item):\n    return item\n#+end_src\n" "return"
      (should (equal (voxmacs-test-taken "take funk name") '("put"))))
    (voxmacs-test-in-mode #'org-mode "#+begin_src lispy\n(defun put (item) item)\n#+end_src\n" "item)"
      (should (equal (voxmacs-test-taken "take funk") '("(defun put (item) item)"))))))

(ert-deftest voxmacs-force-language ()
  (voxmacs-test-at "def put(item):\n    return item\n" "return"
    (should (eq (voxmacs-awake-vocabulary) 'awake))
    (voxmacs-test-from-timer "force python")
    (should (eq (voxmacs-awake-vocabulary) 'code))
    (should (equal (voxmacs-test-taken "take funk") '("def put(item):\n    return item")))
    (voxmacs-test-from-timer "clear language mode")
    (should (eq (voxmacs-awake-vocabulary) 'awake))))

(ert-deftest voxmacs-code-vocabulary-when-any-window-shows-code ()
  (voxmacs-test-at "plain text\n" "text"
    (let ((code (generate-new-buffer "*voxmacs-code-test*")))
      (unwind-protect
          (progn
            (with-current-buffer code (emacs-lisp-mode))
            (should (eq (voxmacs-awake-vocabulary) 'awake))
            (set-window-buffer (split-window) code)
            (should (eq (voxmacs-awake-vocabulary) 'code))
            (should (equal (voxmacs-parse "take funk" (voxmacs-awake-vocabulary))
                           '(:action "take" :modifiers ((:type "containing" :scope "funk")) :mark "this"))))
        (kill-buffer code)))))

(ert-deftest voxmacs-another-windows-own-vocabulary-stays-its-own ()
  (voxmacs-test-at "plain text\n" "text"
    (let ((side (generate-new-buffer "*voxmacs-dictation-test*")))
      (unwind-protect
          (progn
            (with-current-buffer side (setq-local voxmacs-vocabulary 'dictation))
            (set-window-buffer (split-window) side)
            (should (eq (voxmacs-awake-vocabulary) 'awake)))
        (kill-buffer side)))))

(ert-deftest voxmacs-attribute-with-tree-sitter ()
  (voxmacs-test-python "x = obj.attr + 1\n" "attr"
    (should (equal (voxmacs-test-taken "take attribute") '("obj.attr")))))

;;;; Markdown, with markdown-ts-mode

(defun voxmacs-test-markdown-p ()
  (and (require 'markdown-ts-mode nil t)
       (treesit-language-available-p 'markdown)
       (treesit-language-available-p 'markdown-inline)))

(defconst voxmacs-test--markdown
  "# One\n\nSome \"quoted\" text.\n\n```python\n# not a heading\ndef put(item):\n    return item\n```\n\n## Sub\n\nmore\n")

(ert-deftest voxmacs-markdown-prose-is-not-code ()
  (skip-unless (voxmacs-test-markdown-p))
  (voxmacs-test-in-mode #'markdown-ts-mode "# Notes\n\nSome \"quoted\" text.\n" "quoted"
    (should (eq (voxmacs-awake-vocabulary) 'awake))
    (should (equal (voxmacs-test-taken "take string") '("\"quoted\"")))))

(ert-deftest voxmacs-markdown-sections-and-code-blocks ()
  (skip-unless (and (voxmacs-test-markdown-p) (treesit-language-available-p 'python)))
  (voxmacs-test-in-mode #'markdown-ts-mode voxmacs-test--markdown "return"
    (font-lock-ensure)
    (should (eq (voxmacs-awake-vocabulary) 'code))
    (should (equal (voxmacs-test-taken "take funk") '("def put(item):\n    return item")))
    (should (equal (voxmacs-test-taken "take funk name") '("put")))
    (should (string-prefix-p "# One" (car (voxmacs-test-taken "take section")))))
  (voxmacs-test-in-mode #'markdown-ts-mode voxmacs-test--markdown "quoted"
    (font-lock-ensure)
    (should (equal (voxmacs-test-taken "take string") '("\"quoted\"")))
    (should (equal (voxmacs-test-taken "take every section") (list (string-trim-right voxmacs-test--markdown))))
    (goto-char (point-max))
    (should (equal (voxmacs-test-taken "take section") '("## Sub\n\nmore")))))

;;; voxmacs-markup-test.el ends here
