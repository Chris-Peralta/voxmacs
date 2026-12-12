;;; voxmacs-modifiers-test.el --- Scopes and modifier chains -*- lexical-binding: t -*-

(require 'voxmacs-test-helpers)

;;;; Prose scopes, awake vocabulary

(ert-deftest voxmacs-prose-scopes-work-outside-code ()
  (voxmacs-test-at "one fooBarBaz two. Next one here.\n" "Bar"
    (should (equal (voxmacs-test-taken "take char") '("B")))
    (should (equal (voxmacs-test-taken "take sub") '("Bar")))
    (should (equal (voxmacs-test-taken "take token") '("fooBarBaz")))
    (should (equal (voxmacs-test-taken "take sentence") '("one fooBarBaz two.")))
    (should (equal (voxmacs-test-taken "take file") '("one fooBarBaz two. Next one here.\n")))))

(ert-deftest voxmacs-sub-splits-snake-and-capitals ()
  (voxmacs-test-at "make_HTTPServer2\n" "Server"
    (should (equal (voxmacs-test-taken "take every sub") '("make" "HTTP" "Server" "2")))))

(ert-deftest voxmacs-paint-and-link ()
  (voxmacs-test-at "see https://example.com/a?b=1 and foo.bar(baz) now\n" "example"
    (should (equal (voxmacs-test-taken "take link") '("https://example.com/a?b=1"))))
  (voxmacs-test-at "see foo.bar(baz) now\n" "bar"
    (should (equal (voxmacs-test-taken "take paint") '("foo.bar(baz)")))))

(ert-deftest voxmacs-paired-delimiters ()
  (voxmacs-test-at "x (a [b {c <d> \"e\" 'f' `g`}]) y\n" "e"
    (should (equal (voxmacs-test-taken "take quad") '("\"e\"")))
    (should (equal (voxmacs-test-taken "take curly") '("{c <d> \"e\" 'f' `g`}")))
    (should (equal (voxmacs-test-taken "take box") '("[b {c <d> \"e\" 'f' `g`}]")))
    (should (equal (voxmacs-test-taken "take round") '("(a [b {c <d> \"e\" 'f' `g`}])")))
    (should (equal (voxmacs-test-taken "take pair") '("\"e\"")))
    (should (equal (voxmacs-test-taken "take inside curly") '("c <d> \"e\" 'f' `g`"))))
  (voxmacs-test-at "x <d> 'f' `g` y\n" "d"
    (should (equal (voxmacs-test-taken "take diamond") '("<d>"))))
  (voxmacs-test-at "x <d> 'f' `g` y\n" "f"
    (should (equal (voxmacs-test-taken "take twin") '("'f'"))))
  (voxmacs-test-at "x <d> 'f' `g` y\n" "g"
    (should (equal (voxmacs-test-taken "take skis") '("`g`")))))

(defconst voxmacs-test--escaped "s = \"a\\(b \\(c\\)\\) say \\\"hi\\\" \\'yo\\' x\\[y\\]z\"\n")

(ert-deftest voxmacs-escaped-delimiters ()
  (voxmacs-test-at voxmacs-test--escaped "c"
    (should (equal (voxmacs-test-taken "take escaped round") '("\\(c\\)")))
    (should (equal (voxmacs-test-taken "take grand escaped round") '("\\(b \\(c\\)\\)")))
    (should (equal (voxmacs-test-taken "take every escaped round") '("\\(b \\(c\\)\\)"))))
  (voxmacs-test-at voxmacs-test--escaped "hi"
    (should (equal (voxmacs-test-taken "take escaped quad") '("\\\"hi\\\"")))
    (should (equal (voxmacs-test-taken "take inside escaped quad") '("hi"))))
  (voxmacs-test-at voxmacs-test--escaped "yo"
    (should (equal (voxmacs-test-taken "take escaped twin") '("\\'yo\\'"))))
  (voxmacs-test-at voxmacs-test--escaped "y\\]"
    (should (equal (voxmacs-test-taken "take escaped box") '("\\[y\\]")))
    (voxmacs-test-from-timer "chuck inside escaped box")
    (should (string-search "x\\[\\]z" (buffer-string)))))

(ert-deftest voxmacs-inside-and-bounds ()
  (voxmacs-test-at "call(alpha, bravo) end\n" "end"
    (voxmacs-test-from-timer "chuck inside round blue bomb")
    (should (equal (buffer-string) "call() end\n")))
  (voxmacs-test-at "call(alpha, bravo) end\n" "end"
    (voxmacs-test-from-timer "chuck bounds blue bomb")
    (should (equal (buffer-string) "callalpha, bravo end\n")))
  (voxmacs-test-at "call(alpha, bravo) end\n" "end"
    (voxmacs-test-from-timer "chuck round air")
    (should (equal (buffer-string) "call end\n"))))

(ert-deftest voxmacs-head-inside-is-a-chain ()
  (voxmacs-test-at "f(one alpha bravo) x\n" "x"
    (should (equal (voxmacs-test-taken "take head inside round blue bomb") '("one alpha bravo")))))

(ert-deftest voxmacs-ordinals-count-in-the-iteration-scope ()
  (voxmacs-test-at "alpha one two bravo\nnext line\n\nother\n" "two"
    (should (equal (voxmacs-test-taken "take second token") '("one")))
    (should (equal (voxmacs-test-taken "take last token") '("bravo")))
    (should (equal (voxmacs-test-taken "take second last token") '("two")))
    (should (equal (voxmacs-test-taken "take first line") '("alpha one two bravo")))
    (should (equal (voxmacs-test-taken "take last line") '("next line")))
    (should (equal (voxmacs-test-taken "take first char air") '("a")))))

(ert-deftest voxmacs-ordinal-ranges ()
  (voxmacs-test-at "alpha one two bravo\nnext line\n" "two"
    (should (equal (voxmacs-test-taken "take first past third token") '("alpha one two")))
    (should (equal (voxmacs-test-taken "take first between last token") '(" one two ")))
    (should (equal (voxmacs-test-taken "take second until last token") '("one two ")))
    (should (equal (voxmacs-test-taken "take second last past last line") '("alpha one two bravo\nnext line")))))

(ert-deftest voxmacs-relative-scopes ()
  (voxmacs-test-at "alpha one two bravo\nnext line\n\nother\n" "two"
    (should (equal (voxmacs-test-taken "take next token") '("bravo")))
    (should (equal (voxmacs-test-taken "take previous token blue bomb") '("two")))
    (should (equal (voxmacs-test-taken "take third previous token blue bomb") '("alpha")))
    (should (equal (voxmacs-test-taken "take next line air") '("next line")))
    (should (equal (voxmacs-test-taken "take next block") '("other")))))

(ert-deftest voxmacs-every-in-the-awake-vocabulary ()
  (voxmacs-test-at "alpha one bravo\n" "one"
    (should (equal (voxmacs-test-taken "take every token") '("alpha" "one" "bravo")))))

(ert-deftest voxmacs-start-of-and-end-of-are-positions ()
  (voxmacs-test-at "alpha bravo\n" "bravo"
    (voxmacs-test-from-timer "take end of air")
    (should (= (point) 6))
    (should-not (region-active-p))
    (voxmacs-test-from-timer "bring air before start of blue bomb")
    (should (equal (buffer-string) "alpha alpha bravo\n"))))

(ert-deftest voxmacs-just-leaves-the-whitespace ()
  (voxmacs-test-at "one alpha two\n" "two"
    (voxmacs-test-from-timer "chuck just air")
    (should (equal (buffer-string) "one  two\n"))))

(ert-deftest voxmacs-leading-and-trailing ()
  (voxmacs-test-at "one   alpha  two\n" "two"
    (voxmacs-test-from-timer "chuck trailing air")
    (should (equal (buffer-string) "one   alphatwo\n"))
    (voxmacs-test-from-timer "chuck leading air")
    (should (equal (buffer-string) "onealphatwo\n"))))

(ert-deftest voxmacs-visible-is-the-window ()
  (voxmacs-test-at "alpha bravo\n" "bravo"
    (should (equal (voxmacs-test-taken "take visible") '("alpha bravo\n")))))

(ert-deftest voxmacs-until-and-between ()
  (voxmacs-test-at "alpha one bravo two\n" "two"
    (should (equal (voxmacs-test-taken "take air until blue bomb") '("alpha one ")))
    (should (equal (voxmacs-test-taken "take air between blue bomb") '(" one ")))))

(ert-deftest voxmacs-range-end-takes-the-start-scope ()
  (voxmacs-test-at "x alpha y\nmiddle\nz bravo w\nlast\n" "last"
    (voxmacs-test-from-timer "chuck line air past blue bomb")
    (should (equal (buffer-string) "last\n"))))

(ert-deftest voxmacs-every-over-a-range ()
  (voxmacs-test-at "alpha\nmid\nbravo\n" "mid"
    (should (equal (voxmacs-test-taken "take every line air past blue bomb") '("alpha" "mid" "bravo")))))

(ert-deftest voxmacs-grand-is-the-enclosing-instance ()
  (voxmacs-test-at "a (b (c) d) e\n" "c"
    (should (equal (voxmacs-test-taken "take grand round") '("(b (c) d)")))))

(ert-deftest voxmacs-missing-scope-changes-nothing ()
  (voxmacs-test-at "alpha bravo\n" "bravo"
    (voxmacs-test-from-timer "chuck round air")
    (should (equal (buffer-string) "alpha bravo\n"))
    (voxmacs-test-from-timer "chuck fifth token")
    (should (equal (buffer-string) "alpha bravo\n"))))

(ert-deftest voxmacs-full-line-keeps-the-indentation ()
  (voxmacs-test-at "  alpha one  \nbravo\n" "one"
    (should (equal (voxmacs-test-taken "take line") '("alpha one")))
    (should (equal (voxmacs-test-taken "take full line") '("  alpha one  ")))
    (voxmacs-test-from-timer "chuck full line")
    (should (equal (buffer-string) "bravo\n"))))

(ert-deftest voxmacs-short-paint-and-short-block-stop-at-the-pair ()
  (voxmacs-test-at "see foo.bar(baz.qux) now\n" "qux"
    (should (equal (voxmacs-test-taken "take paint") '("foo.bar(baz.qux)")))
    (should (equal (voxmacs-test-taken "take short paint") '("baz.qux"))))
  (voxmacs-test-at "f(\n  one\n  two\n)\n" "two"
    (should (equal (voxmacs-test-taken "take short block") '("one\n  two")))))

(ert-deftest voxmacs-instances-of-the-target-text ()
  (voxmacs-test-at "alpha x alpha y alphabet alpha\n" "y"
    (should (equal (voxmacs-test-taken "take every instance air") '("alpha" "alpha" "alpha")))
    (voxmacs-test-from-timer "change next instance air")
    (insert "b")
    (should (equal (buffer-string) "alpha x b y alphabet alpha\n"))))

(ert-deftest voxmacs-content-and-empty-filter-lines ()
  (voxmacs-test-at "one\n\ntwo\n  \nthree\n" "two"
    (should (equal (voxmacs-test-taken "take content every line file") '("one" "two" "three")))
    (voxmacs-test-from-timer "chuck empty every line file")
    (should (equal (buffer-string) "one\ntwo\nthree\n"))))

(ert-deftest voxmacs-its-takes-the-mark-before-it ()
  (voxmacs-test-at "alpha one\nbravo two\n" "two"
    (voxmacs-test-from-timer "bring air after its line")
    (should (equal (buffer-string) "alpha one\nalpha\nbravo two\n"))
    (voxmacs-test-from-timer "take its")
    (should (equal (buffer-string) "alpha one\nalpha\nbravo two\n"))))

(ert-deftest voxmacs-slice-takes-each-line-in-the-start-columns ()
  (voxmacs-test-at "alpha one\nxy\n\nbravo two\n" "one"
    (should (equal (voxmacs-test-taken "take air slice blue bomb") '("alpha" "xy" "bravo")))))

(ert-deftest voxmacs-slice-takes-a-connective ()
  (voxmacs-test-at "alpha one\nxy\n\nbravo two\n" "one"
    (should (equal (voxmacs-test-taken "take air slice past blue bomb") '("alpha" "xy" "bravo")))
    (should (equal (voxmacs-test-taken "take air slice until blue bomb") '("alpha" "xy")))
    (should (equal (voxmacs-test-taken "take air slice between blue bomb") '("xy")))))

(ert-deftest voxmacs-scopes-inside-a-list-command ()
  (voxmacs-test-at "alpha (x) bravo\n" "x"
    (voxmacs-test-from-timer "chuck air and round and blue bomb")
    (should (equal (buffer-string) ""))))

;;;; Code scopes, with tree-sitter

(defconst voxmacs-test--py
  "class Box:\n    def put(self, item, size=3):\n        # store it\n        if size > 2:\n            self.items = [item, 1, 2]\n        data = {\"key\": lambda x: x}\n        return call(item, f(size))\n")

(ert-deftest voxmacs-code-scopes-with-tree-sitter ()
  (voxmacs-test-python voxmacs-test--py "1, 2"
    (should (equal (voxmacs-test-taken "take list") '("[item, 1, 2]")))
    (should (equal (voxmacs-test-taken "take item") '("1")))
    (should (equal (voxmacs-test-taken "take every item") '("item" "1" "2")))
    (should (equal (voxmacs-test-taken "take value") '("[item, 1, 2]")))
    (should (equal (voxmacs-test-taken "take name") '("self.items")))
    (should (equal (voxmacs-test-taken "take class") (list (substring voxmacs-test--py 0 -1))))
    (should (equal (voxmacs-test-taken "take condition") '("size > 2"))))
  (voxmacs-test-python voxmacs-test--py "x: x}"
    (should (equal (voxmacs-test-taken "take lambda") '("lambda x: x")))
    (should (equal (voxmacs-test-taken "take map") '("{\"key\": lambda x: x}")))
    (should (equal (voxmacs-test-taken "take key") '("\"key\""))))
  (voxmacs-test-python voxmacs-test--py "ey\":"
    (should (equal (voxmacs-test-taken "take string") '("\"key\"")))
    (should (equal (voxmacs-test-taken "take inside string") '("key"))))
  (voxmacs-test-python voxmacs-test--py "size))"
    (should (equal (voxmacs-test-taken "take call") '("f(size)")))
    (should (equal (voxmacs-test-taken "take grand call") '("call(item, f(size))")))
    (should (equal (voxmacs-test-taken "take first arg grand call") '("item"))))
  (voxmacs-test-python voxmacs-test--py "store"
    (should (equal (voxmacs-test-taken "take comment") '("# store it")))
    (should (equal (voxmacs-test-taken "take name funk") '("put")))
    (should (equal (voxmacs-test-taken "take next statement") '("if size > 2:\n            self.items = [item, 1, 2]")))))

(defconst voxmacs-test--py-branches
  "def run(a, b):\n    if a:\n        go(a)\n    elif b:\n        go(b)\n    else:\n        stop()\n    try:\n        x = obj.attr\n    except E:\n        pass\n")

(ert-deftest voxmacs-code-parts-with-tree-sitter ()
  (voxmacs-test-python voxmacs-test--py "store"
    (should (equal (voxmacs-test-taken "take class name") '("Box")))
    (should (equal (voxmacs-test-taken "take funk name") '("put")))
    (should (equal (voxmacs-test-taken "take params") '("(self, item, size=3)")))
    (should (equal (voxmacs-test-taken "take every funk name file") '("put"))))
  (voxmacs-test-python voxmacs-test--py "size))"
    (should (equal (voxmacs-test-taken "take invoke") '("f")))
    (should (equal (voxmacs-test-taken "take invoke grand call") '("call")))
    (should (equal (voxmacs-test-taken "take identifier") '("size")))
    (should (equal (voxmacs-test-taken "take every identifier grand call") '("call" "item" "f" "size")))))

(ert-deftest voxmacs-branches-with-tree-sitter ()
  (voxmacs-test-python voxmacs-test--py-branches "b)\n    else"
    (should (equal (voxmacs-test-taken "take branch") '("elif b:\n        go(b)")))
    (should (equal (voxmacs-test-taken "take every branch")
                   '("if a:\n        go(a)" "elif b:\n        go(b)" "else:\n        stop()")))
    (should (equal (voxmacs-test-taken "take previous branch") '("if a:\n        go(a)")))
    (should (equal (voxmacs-test-taken "take if state")
                   '("if a:\n        go(a)\n    elif b:\n        go(b)\n    else:\n        stop()"))))
  (voxmacs-test-python voxmacs-test--py-branches "obj"
    (should (equal (voxmacs-test-taken "take branch") '("try:\n        x = obj.attr")))
    (should (equal (voxmacs-test-taken "take next branch") '("except E:\n        pass")))))

(ert-deftest voxmacs-code-scopes-without-tree-sitter ()
  (voxmacs-test-with-buffer "(defun f (x)\n  ;; note\n  (list \"s\" (g x)))\n" nil
    (emacs-lisp-mode)
    (goto-char (1+ (string-search "x)))" (buffer-string))))
    (should (equal (voxmacs-test-taken "take call") '("(g x)")))
    (goto-char (1+ (string-search "s\"" (buffer-string))))
    (should (equal (voxmacs-test-taken "take string") '("\"s\"")))
    (goto-char (1+ (string-search "note" (buffer-string))))
    (should (equal (voxmacs-test-taken "take comment") '(";; note")))))

(ert-deftest voxmacs-code-vocabulary-follows-the-parser ()
  (skip-unless (and (fboundp 'treesit-language-available-p) (treesit-language-available-p 'python)))
  (voxmacs-test-with-buffer "x = [1, 2]\n" nil
    (text-mode)
    (treesit-parser-create 'python)
    (should (eq (voxmacs-buffer-vocabulary) 'code))))

;;; voxmacs-modifiers-test.el ends here
