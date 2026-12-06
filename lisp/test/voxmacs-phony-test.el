;;; voxmacs-phony-test.el --- Tests of the phony grammar -*- lexical-binding: t -*-

(require 'ert)
(require 'voxmacs-test-helpers)
(require 'voxmacs-vocabulary)

(ert-deftest voxmacs-vocabulary-file-is-current ()
  "grammar/vocabulary.json is what tools/phony-export.sh writes now."
  (let ((file (make-temp-file "voxmacs-vocabulary" nil ".json")))
    (unwind-protect
        (let ((inhibit-message t))
          (phony-export-to 'voxmacs file)
          (should (equal (with-temp-buffer (insert-file-contents file) (buffer-string))
                         (with-temp-buffer (insert-file-contents voxmacs-vocabulary-file) (buffer-string)))))
      (delete-file file))))

(defmacro voxmacs-test-with-user-rules (&rest body)
  "Run BODY with the user's phony rules greet, which takes a friend, and
twice, which voxmacs cannot say, given to the voxmacs engine."
  (declare (indent 0))
  `(unwind-protect
       (progn
         (phony-define-dictionary voxmacs-test-friend '(("Bob" . "Bob") ("sue ellen" . "Sue Ellen")))
         (phony-defun voxmacs-test-greet ("greet" voxmacs-test-friend) :interactive t
           (insert "hello " voxmacs-test-friend))
         (phony-defun voxmacs-test-twice ("twice" voxmacs-test-greet) :interactive t
           (ignore voxmacs-test-greet))
         (phony-engine-export 'voxmacs (phony-current-grammar))
         ,@body)
     (dolist (rule '(voxmacs-test-twice voxmacs-test-greet voxmacs-test-friend))
       (phony-remove-rule rule))
     (voxmacs-grammar-set-user-commands nil)))

(ert-deftest voxmacs-user-phony-rule-runs ()
  (voxmacs-test-with-user-rules
    (voxmacs-test-at "alpha bravo\n" "bravo"
      (voxmacs-test-from-timer "greet sue ellen")
      (should (equal (buffer-string) "alpha hello Sue Ellenbravo\n")))))

(ert-deftest voxmacs-user-phony-rule-is-scratched ()
  (voxmacs-test-with-user-rules
    (voxmacs-test-at "alpha bravo\n" "bravo"
      (voxmacs-test-from-timer "greet bob")
      (should (equal (buffer-string) "alpha hello Bobbravo\n"))
      (voxmacs-test-from-timer "scratch that")
      (should (equal (buffer-string) "alpha bravo\n")))))

(ert-deftest voxmacs-user-phony-rule-error-stops-the-chain ()
  (voxmacs-test-with-user-rules
    (phony-defun voxmacs-test-fail "fail now" :interactive t (error "Boom"))
    (phony-engine-export 'voxmacs (phony-current-grammar))
    (unwind-protect
        (voxmacs-test-at "alpha bravo\n" "bravo"
          (let (messages)
            (cl-letf (((symbol-function 'message)
                       (lambda (fmt &rest args) (when fmt (push (apply #'format fmt args) messages)))))
              (voxmacs-test-from-timer "fail now then chuck air"))
            (should (seq-some (lambda (m) (string-match-p "\\`voxmacs: Boom" m)) messages)))
          (should (equal (buffer-string) "alpha bravo\n")))
      (phony-remove-rule 'voxmacs-test-fail))))

(ert-deftest voxmacs-user-phony-rules-chain ()
  (voxmacs-test-with-user-rules
    (voxmacs-test-at "alpha bravo\n" "bravo"
      (voxmacs-test-from-timer "chuck air then greet bob")
      (should (equal (buffer-string) "hello Bobbravo\n")))
    (voxmacs-test-at "alpha bravo\n" "bravo"
      (voxmacs-test-from-timer "greet sue ellen then chuck air")
      (should (equal (buffer-string) "hello Sue Ellenbravo\n")))))

(ert-deftest voxmacs-user-phony-rules-chain-together ()
  (voxmacs-test-with-user-rules
    (should (equal (mapcar #'car (voxmacs-grammar-parse-chain "greet bob then greet sue ellen" 'awake))
                   '("greet bob" "greet sue ellen")))
    (voxmacs-test-at "alpha bravo\n" "bravo"
      (voxmacs-test-from-timer "greet bob greet sue ellen")
      (should (equal (buffer-string) "alpha hello Bobhello Sue Ellenbravo\n")))))

(ert-deftest voxmacs-user-phony-rule-is-sent-to-the-helper ()
  (voxmacs-test-with-user-rules
    (let ((vocabulary (voxmacs-grammar-protocol-vocabulary 'awake)))
      (should (seq-contains-p (alist-get 'templates vocabulary) "greet <user-voxmacs-test-friend>"))
      (should (equal (alist-get 'user-voxmacs-test-friend (alist-get 'slots vocabulary)) ["bob" "sue ellen"]))
      (should-not (seq-contains-p (alist-get 'ends (alist-get 'chain vocabulary)) "greet <user-voxmacs-test-friend>"))
      (should-not (seq-some (lambda (tm) (string-prefix-p "twice" tm)) (alist-get 'templates vocabulary))))
    (should (seq-some (lambda (d) (string-search "voxmacs-test-twice" (phony-diagnostic-message d)))
                      (phony-engine-diagnostics 'voxmacs (phony-current-grammar))))
    (phony-dictionary-put "al" 'voxmacs-test-friend "Al")
    (phony-engine-update-dictionaries 'voxmacs (phony-current-grammar) nil)
    (should (member "al" (cdr (assoc "user-voxmacs-test-friend" (voxmacs-grammar-slots)))))))

(ert-deftest voxmacs-user-phony-rule-only-runs-awake ()
  (voxmacs-test-with-user-rules
    (with-temp-buffer
      (should-not (voxmacs-grammar-parse "greet sue ellen" 'asleep))
      (should (equal (voxmacs-grammar-parse "greet sue ellen" 'dictation)
                     '(:command "prose" :text "greet sue ellen")))
      (should (equal (buffer-string) "")))))

(ert-deftest voxmacs-user-phony-rule-with-one-free-word-is-left-out ()
  (unwind-protect
      (progn
        (phony-defun voxmacs-test-call ("call" phony--builtin-word) :interactive t
          (ignore phony--builtin-word))
        (phony-engine-export 'voxmacs (phony-current-grammar))
        (should-not (seq-some (lambda (tm) (string-prefix-p "call" tm))
                              (alist-get 'templates (voxmacs-grammar-protocol-vocabulary 'awake))))
        (should (seq-some (lambda (d) (string-search "voxmacs-test-call" (phony-diagnostic-message d)))
                          (phony-engine-diagnostics 'voxmacs (phony-current-grammar)))))
    (phony-remove-rule 'voxmacs-test-call)
    (voxmacs-grammar-set-user-commands nil)))

(ert-deftest voxmacs-user-phony-rule-with-too-many-alternatives-is-left-out ()
  (unwind-protect
      (progn
        (eval `(phony-defun voxmacs-test-many ,(make-list 12 '(| "a" "b" "c" "d" "e" "f" "g" "h"))
                 :interactive t t)
              t)
        (let ((start (float-time)))
          (should (seq-some (lambda (d) (string-search "more than 64" (phony-diagnostic-message d)))
                            (phony-engine-diagnostics 'voxmacs (phony-current-grammar))))
          (should (< (- (float-time) start) 5))))
    (phony-remove-rule 'voxmacs-test-many)))

(ert-deftest voxmacs-user-rules-with-voxmacs-properties-are-the-users ()
  (unwind-protect
      (progn
        (phony-defun voxmacs-test-odd "odd one" :interactive t
          :properties (:literal "odd" :part awake :chain separator)
          (insert "odd"))
        (phony-engine-export 'voxmacs (phony-current-grammar))
        (voxmacs-test-at "alpha bravo\n" "bravo"
          (voxmacs-test-from-timer "chuck air then odd one")
          (should (equal (buffer-string) "oddbravo\n"))))
    (phony-remove-rule 'voxmacs-test-odd)
    (voxmacs-grammar-set-user-commands nil)))

(ert-deftest voxmacs-mode-gives-phony-back-its-engine ()
  (let ((engine phony-recognition-engine)
        (evaluate phony-ast-evaluation-function)
        (mode phony-mode))
    (cl-letf (((symbol-function 'voxmacs--stop) #'ignore))
      (unwind-protect
          (progn
            (voxmacs-mode 1)
            (voxmacs-mode 1)
            (should (eq phony-recognition-engine 'voxmacs)))
        (voxmacs-mode -1)))
    (should (eq phony-recognition-engine engine))
    (should (eq phony-ast-evaluation-function evaluate))
    (should (eq phony-mode mode))))

(provide 'voxmacs-phony-test)
