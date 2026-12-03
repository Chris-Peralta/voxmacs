;;; voxmacs-docs-test.el --- The docs agree with the definitions -*- lexical-binding: t -*-

;; tools/docs.sh rewrites the generated docs with `voxmacs-test-docs-write'.

(require 'ert)
(require 'voxmacs)

(defconst voxmacs-test--docs
  (expand-file-name "../../docs/" (file-name-directory (or load-file-name buffer-file-name))))

(defconst voxmacs-test--generated-start "<!-- Generated from the definitions by tools/docs.sh. -->\n| | Cursorless / Talon | voxmacs |\n|---|---|---|\n")
(defconst voxmacs-test--generated-end "<!-- End of generated rows. -->")

(defun voxmacs-test--shipped (registry)
  "REGISTRY's entries in definition order, without those defined at runtime."
  (let ((custom (append (alist-get 'custom-actions voxmacs--tables)
                        (mapcan (lambda (c) (copy-sequence (alist-get (car c) voxmacs--tables)))
                                voxmacs--command-conditions))))
    (seq-remove (lambda (e) (member (car e) custom)) (reverse registry))))

(defun voxmacs-test--md (text)
  "TEXT as Markdown, with argument names such as COUNT in lower case."
  (let ((case-fold-search nil))
    (replace-regexp-in-string
     "\\<\\(COUNT\\|FORMATTER\\|KEYS\\|LANGUAGE\\|NAME\\|POSITION\\|TEXT\\)\\>" #'downcase
     (replace-regexp-in-string "|" "\\\\|" (replace-regexp-in-string "`\\([^`']+\\)'" "`\\1`" text))
     t)))

(defun voxmacs-test--difference-rows ()
  (mapconcat (pcase-lambda (`(,name . ,props))
               (pcase-let ((`(,label ,theirs ,ours) (plist-get props :cursorless)))
                 (format "| %s | %s | %s |\n" (or label name) theirs ours)))
             (seq-filter (lambda (e) (plist-get (cdr e) :cursorless))
                         (append (voxmacs-test--shipped voxmacs--actions) (voxmacs-test--shipped voxmacs--commands)))
             ""))

(defun voxmacs-test--cheat-sheet ()
  (let ((table (lambda (registry)
                 (let ((shipped (mapcar #'car (voxmacs-test--shipped (symbol-value registry)))))
                   (concat "| Say | Does |\n|---|---|\n"
                           (mapconcat (pcase-lambda (`(,name ,sayings ,command))
                                        (when (member name shipped)
                                          (format "| %s | %s |\n" (mapconcat (lambda (s) (format "`%s`" s)) sayings ", ")
                                                  (voxmacs-test--md (voxmacs-help-summary command)))))
                                      (voxmacs-help-entries registry) ""))))))
    (concat "# Actions and commands\n\n"
            "Generated from the definitions by tools/docs.sh; `M-x voxmacs-help`\n"
            "lists the same with your spoken forms and custom rows. Words in\n"
            "`<angle brackets>` name a list or a rule, such as `<target>` for a hat\n"
            "or \"this\" and `<small>` for a number; [brackets] are optional. The\n"
            "last target can also be \"seek\" or \"seek back\" and its text: \"take\n"
            "seek total\" selects the next \"total\" after the cursor. Each is also an\n"
            "Emacs command, `voxmacs-say-` and its words with hyphens: M-x runs an\n"
            "action on the selection or the cursor.\n\n"
            "## Actions\n\n"
            (funcall table 'voxmacs--actions)
            "\n## Commands\n\n"
            (funcall table 'voxmacs--commands))))

(defun voxmacs-test--file (name)
  (with-temp-buffer
    (insert-file-contents (expand-file-name name voxmacs-test--docs))
    (buffer-string)))

(defun voxmacs-test--with-rows (text)
  "TEXT, the differences doc, with its generated rows made anew."
  (let ((start (+ (string-search voxmacs-test--generated-start text) (length voxmacs-test--generated-start)))
        (end (string-search voxmacs-test--generated-end text)))
    (concat (substring text 0 start) (voxmacs-test--difference-rows) (substring text end))))

(defun voxmacs-test-docs-write ()
  (let ((write (lambda (name text)
                 (with-temp-file (expand-file-name name voxmacs-test--docs) (insert text)))))
    (funcall write "voxmacs-differences.md" (voxmacs-test--with-rows (voxmacs-test--file "voxmacs-differences.md")))
    (funcall write "commands.md" (voxmacs-test--cheat-sheet))))

(ert-deftest voxmacs-docs-match-the-definitions ()
  (let ((differences (voxmacs-test--file "voxmacs-differences.md")))
    (should (equal differences (voxmacs-test--with-rows differences))))
  (should (equal (voxmacs-test--file "commands.md") (voxmacs-test--cheat-sheet))))

(ert-deftest voxmacs-help-lists-what-to-say-as-renamed ()
  (let ((voxmacs-spoken-forms '(("chuck" . "remove"))))
    (unwind-protect
        (progn
          (customize-set-variable 'voxmacs-custom-commands '(("shout here" vc-next-action)))
          (save-window-excursion (voxmacs-help))
          (with-current-buffer "*voxmacs help*"
            (should (string-search "remove <target>" (buffer-string)))
            (should-not (string-search "chuck <target>" (buffer-string)))
            (should (string-search "shout here\n      voxmacs-say-shout-here  Call `vc-next-action'." (buffer-string)))))
      (customize-set-variable 'voxmacs-custom-commands nil))))

(ert-deftest voxmacs-help-search-lists-the-sayings-with-the-words ()
  (voxmacs-test-with-buffer "" nil
    (save-window-excursion
      (voxmacs-test-from-timer "help search scratch")
      (with-current-buffer "*voxmacs help*"
        (should (string-search "scratch that" (buffer-string)))
        (should-not (string-search "chuck <target>" (buffer-string)))))))

(ert-deftest voxmacs-help-lists-say-each-word-and-what-it-stands-for ()
  (let ((voxmacs-spoken-forms '(("air" . "alpha"))))
    (voxmacs-test-with-buffer "" nil
      (save-window-excursion
        (voxmacs-test-from-timer "help alphabet")
        (with-current-buffer "*voxmacs help*"
          (should (string-match-p "^  alpha +a$" (buffer-string))))
        (voxmacs-test-from-timer "help formatters")
        (with-current-buffer "*voxmacs help*"
          (should (string-match-p "^  snake +hello_world$" (buffer-string))))))))

(ert-deftest voxmacs-help-names-the-language-only-for-code-words ()
  (voxmacs-test-with-buffer "x = 1\n" nil
    (python-mode)
    (save-window-excursion
      (voxmacs-test-from-timer "help alphabet")
      (with-current-buffer "*voxmacs help*"
        (should (string-match-p "^Alphabet$" (buffer-string))))
      (voxmacs-test-from-timer "help operators")
      (with-current-buffer "*voxmacs help*"
        (help-xref-go-back (current-buffer))
        (should (string-match-p "^Alphabet$" (buffer-string)))
        (help-xref-go-forward (current-buffer))
        (should (string-match-p "^Operators in python" (buffer-string)))
        (should (string-match-p "^  plus +\\+ ?$" (buffer-string)))))))

(ert-deftest voxmacs-help-lists-code-words-with-what-they-type-here ()
  (voxmacs-test-with-buffer "x = 1\n" nil
    (python-mode)
    (save-window-excursion
      (voxmacs-test-from-timer "help operators")
      (with-current-buffer "*voxmacs help*"
        (should (string-match-p "^Operators in python" (buffer-string)))
        (should (string-match-p "^  plus +\\+ ?$" (buffer-string))))
      (voxmacs-test-from-timer "help reserved")
      (with-current-buffer "*voxmacs help*"
        (should (string-match-p "^  return +return" (buffer-string)))
        (should (string-match-p "^  self dot +self\\.$" (buffer-string)))
        (should (string-match-p "^  value error +ValueError$" (buffer-string))))
      (voxmacs-help-functions)
      (with-current-buffer "*voxmacs help*"
        (should (string-match-p "^  length +len$" (buffer-string)))
        (should (string-match-p "^  jason +json$" (buffer-string))))
      (voxmacs-test-from-timer "help pairs")
      (with-current-buffer "*voxmacs help*"
        (should (string-match-p "^  curly +{}$" (buffer-string)))))))

(ert-deftest voxmacs-run-command-completion-shows-what-each-does ()
  (let* ((table (voxmacs--saying-table))
         (annotate (alist-get 'annotation-function (cdr (funcall table "" nil 'metadata)))))
    (should (member "scratch that" (all-completions "scratch" table)))
    (should (string-search "Undo" (funcall annotate "scratch that")))))

(ert-deftest voxmacs-suggests-what-to-say-for-a-typed-command-once ()
  (let ((voxmacs-suggest-sayings t)
        (voxmacs-help--suggested nil)
        (messages nil))
    (cl-letf (((symbol-function 'message) (lambda (fmt &rest args) (push (apply #'format fmt args) messages))))
      (let ((this-command 'other-window)) (voxmacs-help-suggest))
      (let ((this-command 'other-window)) (voxmacs-help-suggest))
      (let ((this-command 'forward-char)) (voxmacs-help-suggest)))
    (should (equal messages '("voxmacs: say \"split next\" for other-window")))))

(defmacro voxmacs-test-with-mode (&rest body)
  (declare (indent 0))
  `(progn (voxmacs-mode 1)
          (unwind-protect (save-window-excursion ,@body) (voxmacs-mode -1))))

(ert-deftest voxmacs-describe-function-says-how-to-call-it ()
  (let ((voxmacs-spoken-forms '(("run" . "launch"))))
    (unwind-protect
        (voxmacs-test-with-mode
          (customize-set-variable 'voxmacs-custom-commands '(("shout here" vc-next-action)))
          (describe-function 'vc-next-action)
          (with-current-buffer (help-buffer)
            (should (string-search "Say: \"shout here\", \"launch vc next action\"" (buffer-string))))
          (describe-function 'voxmacs-say-chuck)
          (with-current-buffer (help-buffer)
            (should (string-search "Say: \"chuck <target>\"" (buffer-string))))
          (describe-function 'car)
          (with-current-buffer (help-buffer)
            (should-not (string-search "Say:" (buffer-string)))))
      (customize-set-variable 'voxmacs-custom-commands nil))))

(ert-deftest voxmacs-state-shows-without-minor-mode-lighters ()
  (let ((shown (lambda () (string-search "voxmacs" (format "%S" mode-line-misc-info)))))
    (voxmacs-test-with-mode
      (should (funcall shown))
      (should-not (cadr (assq (quote voxmacs-mode) minor-mode-alist))))
    (should-not (funcall shown))))

(ert-deftest voxmacs-run-command-completes-what-can-be-said ()
  (let* ((offered nil)
         (completing-read-function (lambda (_prompt table &rest _) (setq offered (all-completions "" table)) "")))
    (cl-letf (((symbol-function 'voxmacs--say-later) #'ignore))
      (call-interactively #'voxmacs-run-command))
    (should (member "chuck <target>" offered))
    (should (member "split right" offered))))

(provide 'voxmacs-docs-test)
