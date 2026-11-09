;;; voxmacs-tutorial-test.el --- The tutorial's exercises work -*- lexical-binding: t -*-

(require 'voxmacs-test-helpers)
(require 'voxmacs-tutorial)

(defun voxmacs-test--say-on (word command &optional context)
  "Run COMMAND followed by the spoken hat of the token WORD.
With CONTEXT, use the WORD inside the first occurrence of that text."
  (hatty-reallocate)
  (let* ((bounds (save-excursion
                   (goto-char (point-min))
                   (if (search-forward (or context word))
                       (cons (match-beginning 0) (match-end 0)))))
         (hat (seq-find (lambda (h)
                          (let ((r (hatty--hat-token-region h)))
                            (and (equal (buffer-substring-no-properties (car r) (cdr r)) word)
                                 (<= (car bounds) (car r)) (<= (cdr r) (cdr bounds))
                                 (voxmacs-test--letter-word (hatty--hat-character h)))))
                        hatty--hats)))
    (should hat)
    (voxmacs-run-command (concat command " " (voxmacs-test--spoken-target hat)))))

(defmacro voxmacs-test-tutorial (opener from to &rest body)
  "Run BODY in the buffer OPENER shows, narrowed from line FROM to line TO."
  (declare (indent 3))
  `(save-window-excursion
     (with-current-buffer (window-buffer (progn (,opener) (selected-window)))
       (delete-other-windows)
       (buffer-enable-undo)
       (goto-char (point-min))
       (narrow-to-region (progn (re-search-forward ,from) (goto-char (line-beginning-position)))
                         (progn (re-search-forward ,to) (line-end-position)))
       (goto-char (point-min))
       (hatty-mode 1)
       (let ((voxmacs-flash-duration 0)
             (voxmacs-state 'awake)
             (voxmacs--queue nil)
             (voxmacs--busy nil))
         (unwind-protect (progn ,@body)
           (cl-letf (((symbol-function 'voxmacs--stop) #'ignore))
             (voxmacs-mode -1))
           (kill-buffer))))))

(ert-deftest voxmacs-tutorial-opens-a-private-copy-with-hats ()
  (cl-letf (((symbol-function 'voxmacs--stop) #'ignore))
    (save-window-excursion
      (unwind-protect
          (progn
            (voxmacs-tutorial)
            (should (equal (buffer-name) "*voxmacs tutorial*"))
            (should-not buffer-file-name)
            (should (search-forward "* READ A HAT" nil t))
            (should voxmacs-mode)
            (should hatty-mode))
        (voxmacs-mode -1)
        (kill-buffer "*voxmacs tutorial*")))))

(ert-deftest voxmacs-tutorial-chuck-exercise ()
  (voxmacs-test-tutorial voxmacs-tutorial "This SURELY" "This SURELY"
    (dolist (w '("SURELY" "EXTRA" "IT"))
      (voxmacs-test--say-on w "chuck"))
    (should (equal (buffer-string) "        This line has words in."))))

(ert-deftest voxmacs-tutorial-bring-exercise ()
  (voxmacs-test-tutorial voxmacs-tutorial "My favorite color:" "red green blue"
    (end-of-line)
    (voxmacs-test--say-on "green" "bring")
    (should (string-prefix-p "        My favorite color:green\n" (buffer-string)))))

(ert-deftest voxmacs-tutorial-pre-post-change-exercise ()
  (voxmacs-test-tutorial voxmacs-tutorial "The weather" "The weather"
    (voxmacs-test--say-on "cold" "post")
    (should (looking-back "cold" nil))
    (voxmacs-test--say-on "weather" "pre")
    (should (looking-at "weather"))
    (voxmacs-test--say-on "cold" "change")
    (insert "warm")
    (should (equal (buffer-string) "        The weather is warm today."))))

(ert-deftest voxmacs-tutorial-this-and-that-exercise ()
  (voxmacs-test-tutorial voxmacs-tutorial "Keep this" "Keep this"
    (transient-mark-mode 1)
    (search-forward "SO")
    (voxmacs-run-command "chuck this")
    (voxmacs-test--say-on "Keep" "take")
    (voxmacs-run-command "post that")
    (should-not (region-active-p))
    (should (looking-back "Keep" nil))
    (voxmacs-run-command "change that")
    (insert "Save")
    (should (equal (buffer-string) "        Save this line but drop words."))))

(ert-deftest voxmacs-tutorial-dictate-exercise ()
  (voxmacs-test-tutorial voxmacs-tutorial "Dear team," "Dear team,"
    (transient-mark-mode 1)
    (end-of-line)
    (voxmacs-run-command "say thanks for the quick reply")
    (should (equal (buffer-string) "        Dear team, thanks for the quick reply"))
    (voxmacs-run-command "take that")
    (voxmacs-run-command "sentence see you soon")
    (should (equal (buffer-string) "        Dear team, See you soon"))))

(ert-deftest voxmacs-tutorial-undo-exercise ()
  (voxmacs-test-tutorial voxmacs-tutorial "Nothing here" "Nothing here"
    (let ((before (buffer-string)))
      (voxmacs-test--say-on "worth" "chuck")
      (should-not (equal (buffer-string) before))
      (voxmacs-run-command "scratch that")
      (should (equal (buffer-string) before))
      (voxmacs-test--say-on "worth" "chuck")
      (goto-char (point-max))
      (insert "x")
      (let ((typed (buffer-string)))
        (voxmacs-run-command "scratch that")
        (should (equal (buffer-string) typed))))))

(ert-deftest voxmacs-tutorial-code-exercises ()
  (skip-unless (and (fboundp 'treesit-language-available-p) (treesit-language-available-p 'python)))
  (voxmacs-test-tutorial voxmacs-tutorial-code "^def unused" "^third"
    (should (derived-mode-p 'prog-mode))
    (voxmacs-test--say-on "debug" "chuck arg" "name, debug,")
    (should (string-search "def greet(name, greeting=\"Hello\"):" (buffer-string)))
    (voxmacs-test--say-on "summary" "chuck funk" "return summary")
    (should-not (string-search "def unused" (buffer-string)))
    (voxmacs-test--say-on "message" "take statement" "message = f")
    (should (equal (buffer-substring (region-beginning) (region-end))
                   "message = f\"{greeting}, {name}!\""))
    (deactivate-mark)
    (voxmacs-test--say-on "second" "chuck block" "second = 2")
    (should-not (string-match-p "^\\(first\\|second\\|third\\) =" (buffer-string)))))
