;;; voxmacs-keys-test.el --- Graphemes, glyphs, keys, symbols -*- lexical-binding: t -*-

(require 'voxmacs-test-helpers)

(defun voxmacs-test-pressing (command)
  "Run COMMAND, then the key presses it queued, as the command loop would."
  (voxmacs-test-from-timer command)
  (let ((keys (vconcat unread-command-events)))
    (setq unread-command-events nil)
    (execute-kbd-macro keys)))

(ert-deftest voxmacs-hats-on-digits-symbols-and-special ()
  (voxmacs-test-with-buffer "x = 5 + café;\n"
      '(("default" ?5 5) ("blue" ?+ 7) ("red" ?é 12))
    (should (equal (voxmacs-test-taken "take five") '("5")))
    (should (equal (voxmacs-test-taken "take blue plus") '("+")))
    (should (equal (voxmacs-test-taken "take red special") '("café")))
    (should (equal (voxmacs-test-taken "take red cap") (list (point))))))

(ert-deftest voxmacs-glyphs-and-character-pairs ()
  (voxmacs-test-at "so $a+b$ and |c|\n" "so"
    (should (equal (voxmacs-test-taken "take glyph dollar") '("$")))
    (should (equal (voxmacs-test-taken "take every glyph dollar") '("$" "$")))
    (should (equal (voxmacs-test-taken "take next glyph pipe") '("|"))))
  (voxmacs-test-at "so $a+b$ and |c|\n" "+"
    (should (equal (voxmacs-test-taken "take inside car dollar") '("a+b")))
    (should (equal (voxmacs-test-taken "take outside car dollar") '("$a+b$"))))
  (voxmacs-test-at "f(a, (b))\n" "b"
    (should (equal (voxmacs-test-taken "take outside car left paren") '("(b)")))
    (should (equal (voxmacs-test-taken "take inside car pipe") (list (point))))))

(ert-deftest voxmacs-key-presses ()
  (voxmacs-test-at "one two\n" "two"
    (voxmacs-test-pressing "control air")
    (should (bolp))
    (voxmacs-test-pressing "meta fine")
    (should (looking-at " two"))
    (voxmacs-test-pressing "shift air")
    (voxmacs-test-pressing "dot")
    (voxmacs-test-pressing "press space right paren")
    (should (equal (buffer-string) "oneA. ) two\n"))))

(ert-deftest voxmacs-spelling-symbols-and-pairs ()
  (voxmacs-test-at "x\n" "\n"
    (voxmacs-test-from-timer "spell air bomb" "ship cap" "dub arrow" "round")
    (should (equal (buffer-string) "xabC=>()\n"))
    (should (looking-at ")"))
    (voxmacs-test-from-timer "escaped quad")
    (should (equal (buffer-string) "xabC=>(\\\"\\\")\n"))
    (should (looking-at "\\\\\")"))
    (voxmacs-test-from-timer "scratch that")
    (should (equal (buffer-string) "xabC=>()\n"))))

;;; voxmacs-keys-test.el ends here
