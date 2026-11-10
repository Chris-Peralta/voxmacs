;;; voxmacs-hats-test.el --- Hat resolution tests -*- lexical-binding: t -*-

(require 'voxmacs-test-helpers)

(defmacro voxmacs-test-with-hatty (text &rest body)
  "Run BODY in a selected buffer holding TEXT, with hatty hats allocated."
  (declare (indent 1))
  `(save-window-excursion
     (with-temp-buffer
       (switch-to-buffer (current-buffer))
       (buffer-enable-undo)
       (insert ,text)
       (goto-char (point-min))
       (hatty-mode 1)
       (hatty-reallocate)
       (let ((voxmacs-flash-duration 0)
             (voxmacs-state 'awake)
             (voxmacs--queue nil)
             (voxmacs--busy nil)
             (voxmacs--history nil)
             (voxmacs--that nil))
         ,@body))))

(defun voxmacs-test--resolved (color char)
  (cdr (voxmacs-test-region (voxmacs-hats-resolve color char))))

(ert-deftest voxmacs-hats-resolve-uses-hatty ()
  (voxmacs-test-with-hatty "alpha beta gamma\n"
    (should (equal (voxmacs-test--resolved "default" ?b) '(7 . 11)))
    (should-not (voxmacs-hats-resolve "pink" ?q))))

(ert-deftest voxmacs-hats-every-hatty-hat-resolves-to-its-token ()
  (voxmacs-test-with-hatty "(defun foo (bar baz) (+ bar baz quux))\n"
    (dolist (hat hatty--hats)
      (let ((region (hatty--hat-token-region hat)))
        (should (equal (voxmacs-test--resolved (symbol-name (hatty--hat-color hat))
                                               (hatty--hat-character hat))
                       (cons (marker-position (car region)) (marker-position (cdr region)))))))))

(ert-deftest voxmacs-mode-only-allocates-hats-a-command-can-name ()
  (cl-letf (((symbol-function 'voxmacs--stop) #'ignore))
    (voxmacs-mode 1)
    (unwind-protect
        (voxmacs-test-with-hatty "a aa aaa aaaa aaaaa aaaaaa aaaaaaa aaaaaaaa\n"
          (should hatty--hats)
          (dolist (hat hatty--hats)
            (let ((region (hatty--hat-token-region hat)))
              (should (equal (voxmacs-test--resolved (symbol-name (hatty--hat-color hat)) ?a)
                             (cons (marker-position (car region)) (marker-position (cdr region))))))))
      (voxmacs-mode -1))))

(ert-deftest voxmacs-typed-command-on-hatty-hats ()
  (voxmacs-test-with-hatty "alpha beta gamma"
    (voxmacs-run-command "chuck bomb")
    (should (equal (buffer-string) "alpha gamma"))))

(ert-deftest voxmacs-hats-resolve-in-other-visible-windows ()
  (voxmacs-test-with-hatty "alpha beta gamma"
    (let ((shown (current-buffer)))
      (with-temp-buffer
        (should (equal (voxmacs-test-region (voxmacs-hats-resolve "default" ?b))
                       (cons (buffer-name shown) '(7 . 11))))))))

(ert-deftest voxmacs-hats-ignore-hidden-buffers ()
  (voxmacs-test-with-hatty "alpha beta gamma"
    (switch-to-buffer (get-buffer-create " *voxmacs-other*"))
    (unwind-protect
        (should-not (voxmacs-hats-resolve "default" ?b))
      (kill-buffer " *voxmacs-other*"))))

(ert-deftest voxmacs-hats-pinned-hats-follow-edits ()
  (voxmacs-test-with-buffer "one two three" '(("blue" ?t 5))
    (should (equal (voxmacs-test--resolved "blue" ?t) '(5 . 8)))
    (goto-char 1)
    (insert "zero ")
    (should (equal (voxmacs-test--resolved "blue" ?t) '(10 . 13)))
    (should-not (voxmacs-hats-resolve "red" ?t))))

(ert-deftest voxmacs-hats-pinned-map-accepts-line-and-column ()
  (voxmacs-test-with-buffer "first line\nsecond line\n" '(("green" ?s (2 . 0)))
    (should (equal (voxmacs-test--resolved "green" ?s) '(12 . 18)))))

(defun voxmacs-test--letter-word (char)
  (car (rassoc (string char) (mapcar (lambda (l) (cons (symbol-name (car l)) (cdr l)))
                                     (voxmacs-grammar--get 'letters)))))

(defun voxmacs-test--spoken-target (hat)
  (let ((color (symbol-name (hatty--hat-color hat))))
    (concat (unless (equal color "default") (concat color " "))
            (voxmacs-test--letter-word (hatty--hat-character hat)))))

(ert-deftest voxmacs-typed-commands-on-a-real-source-file ()
  (save-window-excursion
    (with-temp-buffer
      (insert-file-contents (expand-file-name "voxmacs-actions.el" voxmacs-grammar--lisp-dir))
      (emacs-lisp-mode)
      (switch-to-buffer (current-buffer))
      (buffer-enable-undo)
      (goto-char (point-min))
      (search-forward "(defun voxmacs--run")
      (hatty-mode 1)
      (hatty-reallocate)
      (let ((voxmacs-flash-duration 0)
            (voxmacs-state 'awake)
            (voxmacs--queue nil)
            (voxmacs--busy nil)
            (hats (seq-filter (lambda (h) (voxmacs-test--letter-word (hatty--hat-character h))) hatty--hats))
            (checked 0))
        (should (> (length hats) 20))
        (dolist (hat (seq-take hats 20))
          (let* ((region (hatty--hat-token-region hat))
                 (token (buffer-substring-no-properties (car region) (cdr region))))
            (voxmacs-run-command (concat "take " (voxmacs-test--spoken-target hat)))
            (should (equal (buffer-substring-no-properties (region-beginning) (region-end)) token))
            (deactivate-mark)
            (setq checked (1+ checked))))
        (should (= checked 20))
        (let* ((hat (car hats))
               (region (hatty--hat-token-region hat))
               (beg (marker-position (car region)))
               (token (buffer-substring-no-properties beg (cdr region))))
          (voxmacs-run-command (concat "chuck " (voxmacs-test--spoken-target hat)))
          (should-not (equal (buffer-substring-no-properties beg (min (point-max) (+ beg (length token)))) token))
          (voxmacs-run-command "scratch that")
          (should (equal (buffer-substring-no-properties beg (+ beg (length token))) token)))))))

(ert-deftest voxmacs-typed-command-on-a-hatty-hat-in-another-window ()
  (voxmacs-test-with-hatty "alpha\n"
    (let ((other (get-buffer-create "*voxmacs-other*")))
      (unwind-protect
          (progn
            (with-current-buffer other (insert "quick zebra\n") (hatty-mode 1))
            (set-window-buffer (split-window) other)
            (hatty-reallocate)
            (let ((hat (seq-find (lambda (h) (memq (hatty--hat-character h) '(?q ?z)))
                                 (buffer-local-value 'hatty--hats other))))
              (voxmacs-run-command (concat "chuck " (voxmacs-test--spoken-target hat)))
              (should (equal (buffer-string) "alpha\n"))
              (should (= 1 (length (split-string (with-current-buffer other (buffer-string))))))))
        (kill-buffer other)))))
