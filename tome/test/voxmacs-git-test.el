;;; voxmacs-git-test.el --- Git hunks, conflicts and the debugger -*- lexical-binding: t -*-

(require 'voxmacs-test-helpers)

(defvar edebug-mode)
(defvar gud-minor-mode)

(defmacro voxmacs-test-in-git (committed text &rest body)
  "Run BODY visiting a file of a new git repository, its commit holding
COMMITTED and the saved file TEXT."
  (declare (indent 2))
  `(progn
     (skip-unless (executable-find "git"))
     (let* ((dir (file-name-as-directory (make-temp-file "voxmacs-git" t)))
            (file (expand-file-name "f.txt" dir))
            (default-directory dir)
            (git (lambda (&rest args)
                   (with-temp-buffer
                     (apply #'call-process "git" nil t nil "-c" "user.name=t" "-c" "user.email=t@t" args)
                     (buffer-string)))))
       (unwind-protect
           (progn
             (funcall git "init" "-q")
             (with-temp-file file (insert ,committed))
             (funcall git "add" "f.txt")
             (funcall git "commit" "-q" "-m" "c")
             (voxmacs-test-with-buffer ,text nil
               (let ((inhibit-message t)) (write-file file))
               (vc-refresh-state)
               ,@body))
         (delete-directory dir t)))))

(ert-deftest voxmacs-git-stage-and-unstage-the-hunk-at-the-target ()
  (voxmacs-test-in-git "a\nb\nc\n" "A\nb\nC\n"
    (goto-char (point-min))
    (voxmacs-test-from-timer "git stage this")
    (let ((staged (funcall git "diff" "--cached")))
      (should (string-search "+A" staged))
      (should-not (string-search "+C" staged)))
    (voxmacs-test-from-timer "git no stage this")
    (should (equal (funcall git "diff" "--cached") ""))))

(ert-deftest voxmacs-git-revert-puts-back-the-staged-lines-and-scratches ()
  (voxmacs-test-in-git "a\nb\nc\nd\n" "A\nb\nC\nd\n"
    (goto-char (point-min))
    (forward-line 2)
    (voxmacs-test-from-timer "git restore this")
    (should (equal (buffer-string) "A\nb\nc\nd\n"))
    (voxmacs-test-from-timer "scratch that")
    (should (equal (buffer-string) "A\nb\nC\nd\n"))))

(ert-deftest voxmacs-git-revert-puts-back-deleted-lines ()
  (voxmacs-test-in-git "a\nb\nc\n" "a\nc\n"
    (goto-char (point-min))
    (voxmacs-test-from-timer "git restore this")
    (should (equal (buffer-string) "a\nb\nc\n"))))

(ert-deftest voxmacs-git-no-stage-finds-the-staged-line-below-unstaged-lines ()
  (voxmacs-test-in-git "a\nb\nc\nd\n" "a\nb\nC\nd\n"
    (goto-char (point-min))
    (forward-line 2)
    (voxmacs-test-from-timer "git stage this")
    (goto-char (point-min))
    (insert "new\nnew\n")
    (let ((inhibit-message t)) (save-buffer))
    (forward-line 2)
    (voxmacs-test-from-timer "git no stage this")
    (should (equal (funcall git "diff" "--cached") ""))))

(ert-deftest voxmacs-git-restore-keeps-a-missing-final-newline ()
  (voxmacs-test-in-git "a\nb" "a\nB\n"
    (goto-char (point-min))
    (forward-line 1)
    (voxmacs-test-from-timer "git restore this")
    (should (equal (buffer-string) "a\nb"))))

(ert-deftest voxmacs-git-refuses-an-unsaved-buffer ()
  (voxmacs-test-in-git "a\n" "A\n"
    (insert "x")
    (should-error (voxmacs-test-from-timer "git stage this") :type 'user-error)
    (should (equal (funcall git "diff" "--cached") ""))))

(ert-deftest voxmacs-git-accept-keeps-the-side-of-the-target ()
  (voxmacs-test-with-buffer "<<<<<<< mine\nours\n=======\ntheirs\n>>>>>>> other\n" nil
    (smerge-mode 1)
    (goto-char (point-min))
    (search-forward "theirs")
    (voxmacs-test-from-timer "git accept this")
    (should (equal (buffer-string) "theirs\n"))))

(ert-deftest voxmacs-debugger-words-are-heard-only-while-debugging ()
  (voxmacs-test-with-buffer "" nil
    (let ((steps nil))
      (cl-letf (((symbol-function 'edebug-next-mode)
                 (lambda () (interactive) (push (prefix-numeric-value current-prefix-arg) steps))))
        (voxmacs-test-from-timer "step over two")
        (should-not steps)
        (let ((edebug-mode t))
          (voxmacs-test-from-timer "step over two" "step over"))
        (should (equal steps '(1 2)))))))

(defun voxmacs-test-breakpoint-lines ()
  "The lines edebug shows a breakpoint on."
  (mapcan (lambda (o) (and (equal (overlay-get o 'help-echo) "Breakpoint")
                           (list (line-number-at-pos (overlay-start o)))))
          (overlays-in (point-min) (point-max))))

(ert-deftest voxmacs-debugger-sets-and-clears-break-points ()
  (voxmacs-test-with-buffer "(defun voxmacs-test-edebugged ()\n  (message \"one\"))\n" nil
    (emacs-lisp-mode)
    (goto-char (point-min))
    (edebug-defun)
    (let ((edebug-mode t) (edebug-active t))
      (voxmacs-test-from-timer "break point row two")
      (should (equal (voxmacs-test-breakpoint-lines) '(2)))
      (voxmacs-test-from-timer "clear break point row two")
      (should-not (voxmacs-test-breakpoint-lines)))))

(defmacro voxmacs-test-with-debugger (mode &rest body)
  "Run BODY with gud in MODE talking to a stand-in debugger that echoes
what it is sent into its buffer, bound as `debugger-buffer'."
  (declare (indent 1))
  `(let* ((debugger-buffer (generate-new-buffer "*voxmacs-debugger*"))
          (process (start-process "voxmacs-debugger" debugger-buffer "cat"))
          (gud-comint-buffer debugger-buffer)
          (gud-minor-mode ,mode))
     (unwind-protect
         (progn
           (with-current-buffer debugger-buffer
             (comint-mode)
             (setq-local gud-delete-prompt-marker (make-marker)))
           ,@body)
       (delete-process process)
       (kill-buffer debugger-buffer))))

(defun voxmacs-test-debugger-heard (buffer)
  "The lines the stand-in debugger of BUFFER was sent."
  (while (accept-process-output (get-buffer-process buffer) 0.2))
  (split-string (with-current-buffer buffer (buffer-string)) "\n" t))

(ert-deftest voxmacs-debugger-commands-reach-pdb-and-gdb ()
  (skip-unless (executable-find "cat"))
  (require 'gud)
  (voxmacs-test-with-buffer "" nil
    (voxmacs-test-with-debugger 'pdb
      (voxmacs-test-from-timer "back trace" "debug restart" "list break points")
      (should (equal (voxmacs-test-debugger-heard debugger-buffer) '("where" "restart" "break"))))
    (voxmacs-test-with-debugger 'gdb
      (voxmacs-test-from-timer "back trace" "debug restart")
      (should (equal (voxmacs-test-debugger-heard debugger-buffer) '("backtrace" "run"))))))

(ert-deftest voxmacs-debugger-commands-refuse-other-debuggers ()
  (skip-unless (executable-find "cat"))
  (require 'gud)
  (voxmacs-test-with-buffer "" nil
    (voxmacs-test-with-debugger 'perldb
      (should (equal (should-error (voxmacs-test-from-timer "back trace") :type 'user-error)
                     '(user-error "perldb cannot do that by voice")))
      (should-not (voxmacs-test-debugger-heard debugger-buffer)))))

(provide 'voxmacs-git-test)
