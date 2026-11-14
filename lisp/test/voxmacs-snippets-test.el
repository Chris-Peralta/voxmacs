;;; voxmacs-snippets-test.el --- Snippets by voice -*- lexical-binding: t -*-

(require 'voxmacs-test-helpers)

(defmacro voxmacs-test-with-snippets (&rest body)
  "Run BODY with the snippets \"loop\" and \"guard\", which insert their
name around any wrapped text, and with what \"snip make\" got in `made'."
  (declare (indent 0))
  `(let* ((made nil)
          (voxmacs-snippet-functions
           (list :names (lambda () '("loop" "guard"))
                 :insert (lambda (name text) (insert name "(" (or text "") ")"))
                 :make (lambda (text) (setq made text)))))
     ,@body))

(ert-deftest voxmacs-snip-inserts-and-wraps-a-snippet ()
  (voxmacs-test-with-snippets
    (voxmacs-test-at "one two\n" "two"
      (voxmacs-test-from-timer "snip loop")
      (should (equal (buffer-string) "one loop()two\n"))
      (voxmacs-test-from-timer "scratch that")
      (should (equal (buffer-string) "one two\n"))
      (voxmacs-test-from-timer "guard wrap line")
      (should (equal (buffer-string) "guard(one two)\n"))
      (voxmacs-test-from-timer "snip loop after line")
      (should (equal (buffer-string) "guard(one two)loop()\n")))))

(ert-deftest voxmacs-snip-make-takes-the-target-text ()
  (voxmacs-test-with-snippets
    (voxmacs-test-at "one two\n" "two"
      (voxmacs-test-from-timer "snip make line")
      (should (equal made "one two")))))

(ert-deftest voxmacs-snippets-are-heard-only-when-the-buffer-has-them ()
  (voxmacs-test-at "one\n" "one"
    (let ((voxmacs-snippet-functions (list :names #'ignore)))
      (voxmacs-test-from-timer "snip loop")
      (should (equal (buffer-string) "one\n")))))
