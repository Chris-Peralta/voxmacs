;;; voxmacs-buffers-test.el --- Targets in other windows -*- lexical-binding: t -*-

(require 'voxmacs-test-helpers)

(defmacro voxmacs-test-with-other-window (text other hats &rest body)
  "Like `voxmacs-test-with-buffer' on TEXT, with OTHER shown in a second
window as buffer \"*voxmacs-other*\".  HATS may name that buffer."
  (declare (indent 3))
  `(let ((other-buf (get-buffer-create "*voxmacs-other*")))
     (unwind-protect
         (voxmacs-test-with-buffer ,text ,hats
           (with-current-buffer other-buf
             (buffer-enable-undo)
             (insert ,other)
             (goto-char (point-min))
             (undo-boundary))
           (let ((here (selected-window)))
             (set-window-buffer (split-window) other-buf)
             (select-window here))
           ,@body)
       (kill-buffer other-buf))))

(defconst voxmacs-test--other-hats
  '(("default" ?a 1) ("blue" ?b 7 "*voxmacs-other*") ("green" ?d 1 "*voxmacs-other*")))

(defun voxmacs-test--other ()
  (with-current-buffer "*voxmacs-other*" (buffer-string)))

(ert-deftest voxmacs-edits-a-target-in-another-window-in-place ()
  (voxmacs-test-with-other-window "alpha\n" "delta bravo echo\n" voxmacs-test--other-hats
    (let ((window (selected-window)))
      (goto-char (point-max))
      (voxmacs-test-from-timer "chuck blue bomb")
      (should (equal (voxmacs-test--other) "delta echo\n"))
      (should (equal (buffer-string) "alpha\n"))
      (should (eq (selected-window) window))
      (should (= (point) (point-max))))))

(ert-deftest voxmacs-brings-text-from-another-window-here ()
  (voxmacs-test-with-other-window "alpha " "delta bravo echo\n" voxmacs-test--other-hats
    (goto-char (point-max))
    (voxmacs-test-from-timer "bring blue bomb")
    (should (equal (buffer-string) "alpha bravo"))
    (should (equal (voxmacs-test--other) "delta bravo echo\n"))))

(ert-deftest voxmacs-two-target-commands-cross-buffers ()
  (voxmacs-test-with-other-window "alpha\n" "delta bravo echo\n" voxmacs-test--other-hats
    (voxmacs-test-from-timer "bring air to blue bomb")
    (should (equal (voxmacs-test--other) "delta alpha echo\n"))
    (voxmacs-test-from-timer "swap air with green drum")
    (should (equal (buffer-string) "delta\n"))
    (should (equal (voxmacs-test--other) "alpha alpha echo\n"))))

(ert-deftest voxmacs-take-in-another-window-selects-it ()
  (voxmacs-test-with-other-window "alpha\n" "delta bravo echo\n" voxmacs-test--other-hats
    (transient-mark-mode 1)
    (voxmacs-test-from-timer "take blue bomb")
    (should (eq (window-buffer (selected-window)) (get-buffer "*voxmacs-other*")))
    (with-current-buffer "*voxmacs-other*"
      (should (region-active-p))
      (should (equal (buffer-substring (region-beginning) (region-end)) "bravo")))))

(ert-deftest voxmacs-that-follows-a-target-into-another-buffer ()
  (voxmacs-test-with-other-window "alpha\n" "delta bravo echo\n" voxmacs-test--other-hats
    (voxmacs-test-from-timer "clone blue bomb" "chuck that")
    (should (equal (voxmacs-test--other) "delta bravo echo\n"))
    (should (equal (buffer-string) "alpha\n"))))

(ert-deftest voxmacs-scratch-that-undoes-every-buffer-a-command-changed ()
  (voxmacs-test-with-other-window "alpha\n" "delta bravo echo\n" voxmacs-test--other-hats
    (let ((window (selected-window)))
      (goto-char (point-max))
      (voxmacs-test-from-timer "move blue bomb" "take green drum")
      (should (equal (with-current-buffer buf (buffer-string)) "alpha\nbravo"))
      (should (equal (voxmacs-test--other) "delta echo\n"))
      (voxmacs-test-from-timer "scratch that")
      (should (eq (selected-window) window))
      (voxmacs-test-from-timer "scratch that")
      (should (equal (buffer-string) "alpha\n"))
      (should (equal (voxmacs-test--other) "delta bravo echo\n"))
      (should (= (point) (point-max))))))

(ert-deftest voxmacs-scratch-that-refuses-when-any-changed-buffer-was-typed-in ()
  (voxmacs-test-with-other-window "alpha\n" "delta bravo echo\n" voxmacs-test--other-hats
    (goto-char (point-max))
    (voxmacs-test-from-timer "move blue bomb")
    (with-current-buffer "*voxmacs-other*" (goto-char (point-max)) (insert "typed"))
    (voxmacs-test-from-timer "scratch that")
    (should (equal (buffer-string) "alpha\nbravo"))
    (should (equal (voxmacs-test--other) "delta echo\ntyped"))))

(ert-deftest voxmacs-cursors-cannot-span-buffers ()
  (voxmacs-test-with-other-window "alpha\n" "delta bravo echo\n" voxmacs-test--other-hats
    (let ((messages nil))
      (cl-letf (((symbol-function 'message)
                 (lambda (fmt &rest args) (push (apply #'format fmt args) messages))))
        (voxmacs-test-from-timer "take air and blue bomb"))
      (should (member "voxmacs: cursors can't span buffers" messages))
      (should-not (region-active-p)))
    (voxmacs-test-from-timer "chuck air and blue bomb")
    (should (equal (buffer-string) ""))
    (should (equal (voxmacs-test--other) "delta echo\n"))))

(ert-deftest voxmacs-ranges-stay-in-one-buffer ()
  (voxmacs-test-with-other-window "alpha\n" "delta bravo echo\n" voxmacs-test--other-hats
    (voxmacs-test-from-timer "chuck air past blue bomb")
    (should (equal (buffer-string) "alpha\n"))
    (should (equal (voxmacs-test--other) "delta bravo echo\n"))))

;;; voxmacs-buffers-test.el ends here
