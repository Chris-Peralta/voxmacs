;;; voxmacs-docs-test.el --- The docs agree with the definitions -*- lexical-binding: t -*-

;; tools/docs.sh rewrites the generated docs with `voxmacs-test-docs-write'.

(require 'ert)
(require 'voxmacs)

(defconst voxmacs-test--docs
  (expand-file-name "../../docs/" (file-name-directory (or load-file-name buffer-file-name))))

(defconst voxmacs-test--generated-start "<!-- Generated from the definitions by tools/docs.sh. -->\n| | Cursorless / Talon | voxmacs |\n|---|---|---|\n")
(defconst voxmacs-test--generated-end "<!-- End of generated rows. -->")

(defun voxmacs-test--shipped (registry)
  "REGISTRY's entries in definition order, without those a user's table added."
  (let ((custom (append (alist-get 'custom-actions voxmacs--tables)
                        (alist-get 'custom-commands voxmacs--tables))))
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

(defun voxmacs-test--summary (props)
  "The first sentence of the documentation of the command in PROPS."
  (let ((doc (string-replace "\n" " " (car (split-string (documentation (plist-get props :command) t) "\n\n")))))
    (voxmacs-test--md (if (string-match "\\`.*?\\.\\( \\|\\'\\)" doc) (string-trim (match-string 0 doc)) doc))))

(defun voxmacs-test--cheat-sheet ()
  (let ((table (lambda (registry)
                 (concat "| Say | Does |\n|---|---|\n"
                         (mapconcat (pcase-lambda (`(,name . ,props))
                                      (format "| %s | %s |\n" name (voxmacs-test--summary props)))
                                    (voxmacs-test--shipped registry) "")))))
    (concat "# Actions and commands\n\n"
            "Generated from the definitions by tools/docs.sh. Each is also an\n"
            "Emacs command, `voxmacs-say-` and its words with hyphens: M-x runs\n"
            "an action on the selection or the cursor.\n\n"
            "## Actions\n\nSay the action, then a target: \"chuck air\".\n\n"
            (funcall table voxmacs--actions)
            "\n## Commands\n\n"
            (funcall table voxmacs--commands))))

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

(provide 'voxmacs-docs-test)
