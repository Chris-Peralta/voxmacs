;;; voxmacs-mode-test.el --- voxmacs with no command set but a fixture -*- lexical-binding: t -*-

;; Runs with no command set's files, and none of hatty, cursorfree and
;; multiple-cursors, on the load path.

(require 'ert)
(require 'voxmacs)
(require 'voxmacs-fixture)

;; Typed words are parsed by the helper tools/ert.sh builds.
(setq voxmacs-parse-program
      (expand-file-name "../../incant/dist/incant" (file-name-directory (or load-file-name buffer-file-name))))

(defun voxmacs-test-end () "End `voxmacs-test-say'." (interactive))
(define-key global-map [voxmacs-test-end] #'voxmacs-test-end)

(defun voxmacs-test-say (text)
  "Run TEXT through `voxmacs-execute' from a timer, as a process filter
would, then let the command loop run what it queued."
  (let ((done nil))
    (run-at-time 0 nil (lambda () (unwind-protect (voxmacs-execute text) (setq done t))))
    (while (not done) (accept-process-output nil 0.01))
    (execute-kbd-macro [voxmacs-test-end])))

(defmacro voxmacs-test-in-buffer (&rest body)
  "Run BODY in a selected empty buffer, voxmacs awake."
  (declare (indent 0))
  `(with-temp-buffer
     (save-window-excursion
       (switch-to-buffer (current-buffer))
       (let ((voxmacs-state 'awake))
         (voxmacs-loop--events-mode 1)
         (unwind-protect (progn ,@body)
           (voxmacs-loop--events-mode -1))))))

(ert-deftest voxmacs-a-command-sets-commands-run-with-their-fields ()
  (voxmacs-test-in-buffer
    (voxmacs-test-say "plant apple")
    (should (equal (buffer-string) "apple"))))

(ert-deftest voxmacs-a-chain-runs-each-command-in-turn ()
  (voxmacs-test-in-buffer
    (voxmacs-test-say "say hello then plant pear")
    (should (equal (buffer-string) "hellopear"))))

(defun voxmacs-test-batch (form)
  "What a batch Emacs with this load path prints for FORM."
  (with-output-to-string
    (apply #'call-process (expand-file-name invocation-name invocation-directory) nil standard-output nil
           "-Q" "-batch" (append (mapcan (lambda (dir) (list "-L" dir)) load-path)
                                 (list "--eval" (prin1-to-string form))))))

(ert-deftest voxmacs-a-users-rule-is-heard-runs-and-is-undone-with-no-command-set ()
  (let ((out (voxmacs-test-batch
              `(progn (require 'voxmacs)
                      (setq voxmacs-parse-program ,voxmacs-parse-program)
                      (phony-defun voxmacs-test-hello "hello there" :interactive t (insert "hello"))
                      (voxmacs-mode 1)
                      (switch-to-buffer (generate-new-buffer "said"))
                      (buffer-enable-undo)
                      (voxmacs-run-command "hello there")
                      (prin1 (list voxmacs-mode phony-recognition-engine (buffer-string)))
                      (voxmacs-undo)
                      (prin1 (buffer-string))
                      (voxmacs-mode -1)
                      (prin1 (list voxmacs-mode phony-recognition-engine))))))
    (should (string-suffix-p "(t voxmacs \"hello\")\"\"(nil nil)" (string-trim out)))))

(ert-deftest voxmacs-every-file-loads-on-its-own ()
  (dolist (file (directory-files (file-name-directory (locate-library "voxmacs")) nil "\\`[a-z].*\\.el\\'"))
    (let ((status (apply #'call-process (expand-file-name invocation-name invocation-directory) nil nil nil
                         "-Q" "-batch" (append (mapcan (lambda (dir) (list "-L" dir)) load-path)
                                               (list "-l" (file-name-sans-extension file))))))
      (should (equal (cons file status) (cons file 0))))))

(provide 'voxmacs-mode-test)
;;; voxmacs-mode-test.el ends here
