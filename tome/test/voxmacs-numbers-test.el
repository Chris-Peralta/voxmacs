;;; voxmacs-numbers-test.el --- Counts, line marks, numbers, repeat -*- lexical-binding: t -*-

(require 'voxmacs-test-helpers)

(defconst voxmacs-test--lines "one\ntwo\nthree alpha\nfour\nfive\n")

(ert-deftest voxmacs-counted-scopes ()
  (voxmacs-test-at voxmacs-test--lines "three"
    (should (equal (voxmacs-test-taken "take two lines") '("three alpha\nfour")))
    (should (equal (voxmacs-test-taken "take three lines backward") '("one\ntwo\nthree alpha")))
    (should (equal (voxmacs-test-taken "take every two lines") '("three alpha" "four")))
    (should (equal (voxmacs-test-taken "take next two lines") '("four\nfive")))
    (should (equal (voxmacs-test-taken "take previous two lines") '("one\ntwo")))
    (should (equal (voxmacs-test-taken "take token backward") '("three")))
    (should (equal (voxmacs-test-taken "take four lines backward") (list (point)))))
  (voxmacs-test-at "a b c d e f g h\n" "a"
    (should (equal (voxmacs-test-taken "take first two tokens") '("a b")))
    (should (equal (voxmacs-test-taken "take last three tokens") '("f g h")))
    (should (equal (voxmacs-test-taken "take second two tokens") '("b c")))
    (should (equal (voxmacs-test-taken "take seventh token") '("g")))
    (should (equal (voxmacs-test-taken "take every last two tokens") '("g" "h")))))

(ert-deftest voxmacs-line-marks ()
  (voxmacs-test-at voxmacs-test--lines "three"
    (should (equal (voxmacs-test-taken "take long row two") '("two")))
    (should (equal (voxmacs-test-taken "take up one") '("two")))
    (should (equal (voxmacs-test-taken "take down two") '("five")))
    (should (equal (voxmacs-test-taken "take row four") '("four")))
    (should (equal (voxmacs-test-taken "take long row two past four") '("two\nthree alpha\nfour")))
    (should (equal (voxmacs-test-taken "take up two until down one") '("one\ntwo\nthree alpha\n")))
    (should (equal (voxmacs-test-taken "take last token row three") '("alpha")))
    (should (equal (voxmacs-test-taken "take long row nine") (list (point))))
    (should (equal (voxmacs-test-buffer-after "chuck long row two") "one\nthree alpha\nfour\nfive\n"))))

(ert-deftest voxmacs-number-and-repeat ()
  (voxmacs-test-at "x\n" "\n"
    (voxmacs-test-from-timer "number forty two")
    (should (equal (buffer-string) "x42\n"))
    (voxmacs-test-from-timer "twice")
    (should (equal (buffer-string) "x4242\n"))
    (voxmacs-test-from-timer "number zero" "three times")
    (should (equal (buffer-string) "x4242000\n"))
    (voxmacs-test-from-timer "repeat that two times")
    (should (equal (buffer-string) "x424200000\n"))
    (voxmacs-test-from-timer "scratch that" "again")
    (should (equal (buffer-string) "x4242000\n"))))

(ert-deftest voxmacs-cancel-cancel-drops-the-command ()
  (voxmacs-test-at "alpha bravo\n" "bravo"
    (voxmacs-test-from-timer "chuck air cancel cancel")
    (should (equal (buffer-string) "alpha bravo\n"))
    (voxmacs-test-from-timer "say hello cancel cancel")
    (should (equal (buffer-string) "alpha bravo\n"))))

;;; voxmacs-numbers-test.el ends here
