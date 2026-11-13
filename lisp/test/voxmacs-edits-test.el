;;; voxmacs-edits-test.el --- Clipboard, line edits, drag and redo -*- lexical-binding: t -*-

(require 'voxmacs-test-helpers)

(ert-deftest voxmacs-copy-and-paste-go-through-the-kill-ring ()
  (voxmacs-test-at "alpha one\nbravo two\n" "one"
    (voxmacs-test-from-timer "copy air")
    (should (equal (current-kill 0 t) "alpha"))
    (should (equal (buffer-string) "alpha one\nbravo two\n"))
    (voxmacs-test-from-timer "paste to blue bomb")
    (should (equal (buffer-string) "alpha one\nalpha two\n"))))

(ert-deftest voxmacs-carve-kills-the-target ()
  (voxmacs-test-at "alpha bravo two\n" "two"
    (voxmacs-test-from-timer "carve blue bomb")
    (should (equal (current-kill 0 t) "bravo"))
    (should (equal (buffer-string) "alpha two\n"))))

(ert-deftest voxmacs-comment-toggles-line-comments ()
  (voxmacs-test-at "(alpha)\n(bravo)\n" "(bravo"
    (emacs-lisp-mode)
    (voxmacs-test-from-timer "comment air")
    (should (equal (buffer-string) ";; (alpha)\n(bravo)\n"))
    (voxmacs-test-from-timer "comment air")
    (should (equal (buffer-string) "(alpha)\n(bravo)\n"))))

(ert-deftest voxmacs-comment-fails-without-comment-syntax ()
  (voxmacs-test-at "alpha\n" "alpha"
    (text-mode)
    (voxmacs-test-from-timer "comment air")
    (should (equal (buffer-string) "alpha\n"))))

(ert-deftest voxmacs-indent-and-dedent-shift-lines ()
  (voxmacs-test-at "alpha\nbravo\n" "bravo"
    (let ((standard-indent 4) (indent-tabs-mode nil))
      (voxmacs-test-from-timer "indent air past blue bomb")
      (should (equal (buffer-string) "    alpha\n    bravo\n"))
      (voxmacs-test-from-timer "dedent blue bomb")
      (should (equal (buffer-string) "    alpha\nbravo\n")))))

(ert-deftest voxmacs-join-joins-a-line-with-the-next ()
  (voxmacs-test-at "alpha\nbravo\ncharlie\n" "alpha"
    (voxmacs-test-from-timer "join air")
    (should (equal (buffer-string) "alpha bravo\ncharlie\n"))))

(ert-deftest voxmacs-join-joins-the-lines-of-a-range ()
  (voxmacs-test-at "alpha\nx\nbravo\ncharlie\n" "alpha"
    (voxmacs-test-from-timer "join air past blue bomb")
    (should (equal (buffer-string) "alpha x bravo\ncharlie\n"))))

(ert-deftest voxmacs-break-starts-a-line-at-the-target ()
  (voxmacs-test-at "alpha bravo\n" "alpha"
    (voxmacs-test-from-timer "break blue bomb")
    (should (equal (buffer-string) "alpha\nbravo\n"))))

(ert-deftest voxmacs-drop-float-and-puff-add-blank-lines ()
  (voxmacs-test-at "alpha\nbravo\n" "alpha"
    (voxmacs-test-from-timer "float air")
    (should (equal (buffer-string) "alpha\n\nbravo\n"))
    (voxmacs-test-from-timer "drop air")
    (should (equal (buffer-string) "\nalpha\n\nbravo\n"))
    (voxmacs-test-from-timer "puff blue bomb")
    (should (equal (buffer-string) "\nalpha\n\n\nbravo\n\n"))))

(ert-deftest voxmacs-clone-up-copies-above ()
  (voxmacs-test-at "alpha\nbravo\n" "bravo"
    (voxmacs-test-from-timer "clone up line air")
    (should (equal (buffer-string) "alpha\nalpha\nbravo\n"))))

(ert-deftest voxmacs-give-drops-the-selection-on-the-target ()
  (voxmacs-test-at "alpha bravo\n" "alpha"
    (transient-mark-mode 1)
    (voxmacs-test-from-timer "take air" "give blue bomb")
    (should (region-active-p))
    (voxmacs-test-from-timer "give air")
    (should-not (region-active-p))))

(ert-deftest voxmacs-drag-moves-lines-with-point ()
  (voxmacs-test-at "alpha\nbravo\ncharlie\n" "pha"
    (voxmacs-test-from-timer "drag down air")
    (should (equal (buffer-string) "bravo\nalpha\ncharlie\n"))
    (should (looking-at "pha"))
    (voxmacs-test-from-timer "drag up")
    (should (equal (buffer-string) "alpha\nbravo\ncharlie\n"))
    (should (looking-at "pha"))))

(ert-deftest voxmacs-drag-moves-a-range-of-lines ()
  (voxmacs-test-at "alpha\nbravo\ncharlie\n" "charlie"
    (voxmacs-test-from-timer "drag down air past blue bomb")
    (should (equal (buffer-string) "charlie\nalpha\nbravo\n"))))

(ert-deftest voxmacs-drag-up-on-the-first-line-fails ()
  (voxmacs-test-at "alpha\nbravo\n" "alpha"
    (voxmacs-test-from-timer "drag up")
    (should (equal (buffer-string) "alpha\nbravo\n"))))

(ert-deftest voxmacs-redo-that-undoes-scratch-that ()
  (voxmacs-test-at "alpha bravo two\n" "two"
    (voxmacs-test-from-timer "chuck blue bomb" "scratch that" "redo that")
    (should (equal (buffer-string) "alpha two\n"))
    (voxmacs-test-from-timer "scratch that")
    (should (equal (buffer-string) "alpha bravo two\n"))
    (voxmacs-test-from-timer "chuck air" "redo that")
    (should (equal (buffer-string) "bravo two\n"))))
