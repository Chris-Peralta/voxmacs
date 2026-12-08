;;; voxmacs-edits-test.el --- Clipboard, line edits, drag and redo -*- lexical-binding: t -*-

(require 'voxmacs-test-helpers)

(ert-deftest voxmacs-copy-and-paste-go-through-the-kill-ring ()
  (voxmacs-test-at "alpha one\nbravo two\n" "one"
    (voxmacs-test-from-timer "copy air")
    (should (equal (current-kill 0 t) "alpha"))
    (should (equal (buffer-string) "alpha one\nbravo two\n"))
    (voxmacs-test-from-timer "paste to blue bomb")
    (should (equal (buffer-string) "alpha one\nalpha two\n"))))

(ert-deftest voxmacs-paste-yanks-as-emacs-does ()
  (voxmacs-test-at "alpha one\nbravo two\n" "one"
    (let ((kill-ring nil)
          (yank-transform-functions (list #'upcase)))
      (kill-new (propertize "shout" 'field 'output))
      (voxmacs-test-from-timer "paste to blue bomb")
      (should (equal (buffer-string) "alpha one\nSHOUT two\n"))
      (should-not (get-text-property (+ (string-search "SHOUT" (buffer-string)) 2) 'field)))))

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

(ert-deftest voxmacs-undo-and-redo-replay-voice-commands ()
  (voxmacs-test-at "alpha bravo two\n" "two"
    (voxmacs-test-from-timer "chuck blue bomb")
    (voxmacs-undo)
    (should (equal (buffer-string) "alpha bravo two\n"))
    (voxmacs-redo)
    (should (equal (buffer-string) "alpha two\n"))
    (insert "x")
    (should-error (voxmacs-undo) :type 'user-error)))

(ert-deftest voxmacs-wrap-puts-delimiters-around-the-target ()
  (voxmacs-test-at "alpha bravo\n" "alpha"
    (voxmacs-test-from-timer "round wrap air" "escaped quad wrap blue bomb")
    (should (equal (buffer-string) "(alpha) \\\"bravo\\\"\n"))))

(ert-deftest voxmacs-void-wrap-puts-spaces-around-the-target ()
  (voxmacs-test-at "alpha\n" "alpha"
    (voxmacs-test-from-timer "void wrap air")
    (should (equal (buffer-string) " alpha \n"))))

(ert-deftest voxmacs-repack-swaps-the-delimiters-around-the-target ()
  (voxmacs-test-at "f(alpha) [bravo]\n" "alpha"
    (voxmacs-test-from-timer "box repack air")
    (should (equal (buffer-string) "f[alpha] [bravo]\n"))
    (voxmacs-test-from-timer "curly repack box blue bomb")
    (should (equal (buffer-string) "f[alpha] {bravo}\n"))))

(ert-deftest voxmacs-call-wraps-a-target-as-a-call ()
  (voxmacs-test-at "alpha bravo\n" "alpha"
    (voxmacs-test-from-timer "call air on blue bomb")
    (should (equal (buffer-string) "alpha alpha(bravo)\n"))))

(ert-deftest voxmacs-call-alone-wraps-the-selection ()
  (voxmacs-test-at "alpha bravo\n" "alpha"
    (transient-mark-mode 1)
    (voxmacs-test-from-timer "take blue bomb" "call air")
    (should (equal (buffer-string) "alpha alpha(bravo)\n"))))

(ert-deftest voxmacs-format-rewrites-the-target ()
  (voxmacs-test-at "alpha bravoTwo\n" "alpha"
    (voxmacs-test-from-timer "format snake at blue bomb")
    (should (equal (buffer-string) "alpha bravo_two\n"))
    (voxmacs-test-from-timer "format unformat at blue bomb")
    (should (equal (buffer-string) "alpha bravo two\n"))
    (voxmacs-test-from-timer "format capital at line air")
    (should (equal (buffer-string) "Alpha Bravo Two\n"))))

(ert-deftest voxmacs-increment-and-decrement-change-numbers ()
  (voxmacs-test-at "alpha9 bravo-1\n" "alpha"
    (voxmacs-test-from-timer "increment air")
    (should (equal (buffer-string) "alpha10 bravo-1\n"))
    (voxmacs-test-from-timer "decrement line air")
    (should (equal (buffer-string) "alpha9 bravo-0\n"))))

(ert-deftest voxmacs-increment-fails-without-a-number ()
  (voxmacs-test-at "alpha\n" "alpha"
    (voxmacs-test-from-timer "increment air")
    (should (equal (buffer-string) "alpha\n"))))

(ert-deftest voxmacs-arrange-orders-the-lines-of-a-target ()
  (voxmacs-test-at "charlie\nbravo\nalpha\n" "charlie"
    (voxmacs-test-from-timer "arrange this past air")
    (should (equal (buffer-string) "alpha\nbravo\ncharlie\n"))))

(ert-deftest voxmacs-reverse-swaps-the-texts-of-targets ()
  (voxmacs-test-at "alpha\nbravo\ncharlie\n" "charlie"
    (voxmacs-test-from-timer "reverse air and blue bomb")
    (should (equal (buffer-string) "bravo\nalpha\ncharlie\n"))))

(ert-deftest voxmacs-shuffle-keeps-the-lines ()
  (voxmacs-test-at "alpha\nbravo\ncharlie\n" "alpha"
    (voxmacs-test-from-timer "shuffle air past line this")
    (should (equal (sort (split-string (buffer-string) "\n" t) #'string<) '("alpha" "bravo" "charlie")))))

(ert-deftest voxmacs-extend-adds-to-the-cursors ()
  (voxmacs-test-at "alpha bravo\n" "alpha"
    (transient-mark-mode 1)
    (voxmacs-test-from-timer "take air" "extend blue bomb")
    (should (equal (voxmacs-test-selections) '("alpha" "bravo")))
    (voxmacs-test-from-timer "take air" "extend post blue bomb")
    (should (equal (voxmacs-test-selections) '("alpha" "")))))

(ert-deftest voxmacs-increment-leaves-hyphens-and-decimals-alone ()
  (voxmacs-test-at "alpha n-1 1.5 2026-11-12 -3\n" "alpha"
    (voxmacs-test-from-timer "increment line air")
    (should (equal (buffer-string) "alpha n-2 2.5 2027-12-13 -2\n"))))

(ert-deftest voxmacs-repack-knows-string-delimiters ()
  (voxmacs-test-at "f\"alpha\" \"\"\"bravo\"\"\"\n" "alpha"
    (voxmacs-test-from-timer "round repack air" "box repack blue bomb")
    (should (equal (buffer-string) "f(alpha) [bravo]\n"))))

(ert-deftest voxmacs-repack-keeps-an-escaped-backslash ()
  (voxmacs-test-at "\"alpha\\\\\"\n" "alpha"
    (voxmacs-test-from-timer "round repack air")
    (should (equal (buffer-string) "(alpha\\\\)\n"))))

(ert-deftest voxmacs-repack-takes-each-item-of-a-list ()
  (voxmacs-test-at "(alpha) (bravo)\n" "alpha"
    (voxmacs-test-from-timer "curly repack air and blue bomb")
    (should (equal (buffer-string) "{alpha} {bravo}\n"))))

(ert-deftest voxmacs-arrange-orders-targets-by-position ()
  (voxmacs-test-at "bravo alpha\n" "alpha"
    (voxmacs-test-from-timer "arrange blue bomb and air")
    (should (equal (buffer-string) "alpha bravo\n"))))

(ert-deftest voxmacs-call-on-an-empty-cursor-leaves-point-inside ()
  (voxmacs-test-at "alpha x\n" "x"
    (voxmacs-test-from-timer "call air")
    (should (equal (buffer-string) "alpha alpha()x\n"))
    (should (looking-at ")x"))))

(defun voxmacs-test--lines (n)
  (mapconcat (lambda (i) (format "line %d\n" i)) (number-sequence 1 n)))

(ert-deftest voxmacs-crown-center-and-bottom-scroll-the-target ()
  (voxmacs-test-with-buffer (voxmacs-test--lines 100) '(("default" ?a 400))
    (let ((line (line-number-at-pos 400))
          (height (window-body-height)))
      (voxmacs-test-from-timer "crown air")
      (should (= (line-number-at-pos (window-start)) line))
      (voxmacs-test-from-timer "bottom air")
      (should (= (line-number-at-pos (window-start)) (- line height -1)))
      (voxmacs-test-from-timer "center air")
      (should (< (- line height) (line-number-at-pos (window-start)) line)))))

(ert-deftest voxmacs-collapse-hides-the-lines-after-the-first-until-unfold ()
  (voxmacs-test-with-buffer "alpha\nbeta\ngamma\n" '(("default" ?a 1) ("default" ?g 12))
    (voxmacs-test-from-timer "collapse air past gust")
    (should-not (invisible-p 3))
    (should (invisible-p 8))
    (should (invisible-p 14))
    (voxmacs-test-from-timer "unfold air")
    (should-not (invisible-p 8))
    (should (equal (buffer-string) "alpha\nbeta\ngamma\n"))))

(defun voxmacs-test--faced (face)
  "Text with FACE from an overlay, in buffer order."
  (mapcar (lambda (ov) (buffer-substring (overlay-start ov) (overlay-end ov)))
          (sort (seq-filter (lambda (ov) (eq (overlay-get ov 'face) face))
                            (overlays-in (point-min) (point-max)))
                (lambda (a b) (< (overlay-start a) (overlay-start b))))))

(ert-deftest voxmacs-flash-and-highlight-mark-the-targets ()
  (voxmacs-test-with-buffer "alpha beta gamma" '(("default" ?a 1) ("blue" ?b 7) ("default" ?g 12))
    (voxmacs-test-from-timer "flash air")
    (should (equal (voxmacs-test--faced 'voxmacs-flash) '("alpha")))
    (voxmacs-test-from-timer "highlight air and gust")
    (should (equal (voxmacs-test--faced 'voxmacs-highlight) '("alpha" "gamma")))
    (voxmacs-test-from-timer "highlight blue bomb")
    (should (equal (voxmacs-test--faced 'voxmacs-highlight) '("beta")))
    (voxmacs-test-from-timer "highlight blue bomb")
    (should-not (voxmacs-test--faced 'voxmacs-highlight))))

(ert-deftest voxmacs-language-server-actions-need-eglot ()
  (voxmacs-test-with-buffer "alpha beta" '(("default" ?a 1))
    (let ((results nil))
      (let ((record (lambda (_text result) (push result results))))
        (add-hook 'voxmacs-command-functions record)
        (unwind-protect (voxmacs-test-from-timer "relabel air" "quick fix air")
          (remove-hook 'voxmacs-command-functions record)))
      (should (equal results '(failed failed)))
      (should (equal (buffer-string) "alpha beta")))))

(defun voxmacs-test-rename ()
  (interactive)
  (insert "renamed"))

(ert-deftest voxmacs-language-server-actions-run-a-command-remapped-in-place-of-eglot ()
  (voxmacs-test-with-buffer "alpha beta" '(("default" ?a 1))
    (use-local-map (define-keymap "<remap> <eglot-rename>" #'voxmacs-test-rename))
    (voxmacs-test-from-timer "relabel air")
    (should (equal (buffer-string) "renamedalpha beta"))))

(ert-deftest voxmacs-moving-the-cursor-leaves-the-mark-behind ()
  (voxmacs-test-with-buffer "alpha beta" '(("blue" ?b 7))
    (goto-char 3)
    (voxmacs-test-from-timer "post blue bomb")
    (should (= (point) 11))
    (pop-to-mark-command)
    (should (= (point) 3))))

(ert-deftest voxmacs-fuse-is-scratched-as-one-command ()
  (voxmacs-test-at "a b  c\nnext\n" "b"
    (voxmacs-test-from-timer "fuse line")
    (should (equal (buffer-string) "abc\nnext\n"))
    (voxmacs-test-from-timer "scratch that")
    (should (equal (buffer-string) "a b  c\nnext\n"))))

(defun voxmacs-test-spread (beg end)
  "Upcase BEG to END, type in the minibuffer and fill a new buffer."
  (interactive "r")
  (upcase-region beg end)
  (with-current-buffer (window-buffer (minibuffer-window)) (insert "typed"))
  (with-current-buffer (get-buffer-create "voxmacs-test-new") (insert "made")))

(ert-deftest voxmacs-scratch-undoes-buffers-an-edits-command-made-but-not-the-minibuffer ()
  (voxmacs-test-at "one two\n" "two"
    (unwind-protect
        (progn
          (voxmacs-define-actions 'voxmacs-test '(("spread" voxmacs-test-spread :edits t)))
          (voxmacs-test-from-timer "spread line")
          (with-current-buffer (window-buffer (minibuffer-window)) (erase-buffer))
          (voxmacs-test-from-timer "scratch that")
          (should (equal (buffer-string) "one two\n"))
          (should (equal (with-current-buffer "voxmacs-test-new" (buffer-string)) "")))
      (voxmacs-define-actions 'voxmacs-test nil)
      (when (get-buffer "voxmacs-test-new") (kill-buffer "voxmacs-test-new")))))

(define-minor-mode voxmacs-test-hunks-mode "For tests.")

(ert-deftest voxmacs-actions-for-a-mode-are-heard-only-while-it-is-on ()
  (voxmacs-test-at "one two\n" "two"
    (unwind-protect
        (progn
          (voxmacs-define-actions 'voxmacs-test '(("shout here" upcase-region :edits t)) :when 'voxmacs-test-hunks-mode)
          (should-not (voxmacs-grammar-parse "shout here line" 'awake))
          (voxmacs-test-hunks-mode 1)
          (voxmacs-test-from-timer "shout here line")
          (should (equal (buffer-string) "ONE TWO\n"))
          (voxmacs-test-from-timer "scratch that")
          (should (equal (buffer-string) "one two\n")))
      (voxmacs-define-actions 'voxmacs-test nil))))
