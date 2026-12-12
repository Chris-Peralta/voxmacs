;;; voxmacs-phony-test.el --- Tests of the phony grammar -*- lexical-binding: t -*-

(require 'ert)
(require 'voxmacs-test-helpers)
(require 'voxmacs-vocabulary)
(require 'voxmacs-grammar)

(ert-deftest voxmacs-vocabulary-file-is-current ()
  "grammar/vocabulary.json is what tools/phony-export.sh writes now."
  (let ((file (make-temp-file "voxmacs-vocabulary" nil ".json")))
    (unwind-protect
        (let ((inhibit-message t))
          (voxmacs-phony-write file)
          (should (equal (with-temp-buffer (insert-file-contents file) (buffer-string))
                         (with-temp-buffer (insert-file-contents (expand-file-name "../grammar/vocabulary.json" voxmacs-grammar--lisp-dir)) (buffer-string)))))
      (delete-file file))))

(require 'phony-stdlib)

(defconst voxmacs-test-user-rules
  '((phony-define-dictionary voxmacs-test-friend '(("Bob" . "Bob") ("sue ellen" . "Sue Ellen")))
    (phony-defun voxmacs-test-greet ("greet" voxmacs-test-friend) :interactive t
      (insert "hello " voxmacs-test-friend))
    (phony-defun voxmacs-test-twice ("twice" voxmacs-test-greet) :interactive t
      (ignore voxmacs-test-greet))
    (phony-defun voxmacs-test-stars ("stars" number) :interactive t
      (insert (make-string number ?*)))
    (phony-defun voxmacs-test-ticks ("ticks" (ticks (+ "tick"))) :interactive t
      (insert (make-string (length ticks) ?.)))
    (phony-defun voxmacs-test-pause ("pause" (ticks (* "tick")) "now") :interactive t
      (insert (format "%d" (length ticks))))
    (phony-defun voxmacs-test-echo ("echo" (word phony--builtin-word) "twice") :interactive t
      (insert word word))
    (phony-defun voxmacs-test-hunt ("hunt" (words phony--builtin-phrase) "backward") :interactive t
      (insert "<" words ">"))
    (phony-defun voxmacs-test-maybe ("maybe" (words (? phony--builtin-phrase)) "done") :interactive t
      (insert "[" (or words "") "]"))
    (phony-defun voxmacs-test-callee ((| (seq "call" (name phony--builtin-phrase)) (nobody "nobody"))) :interactive nil
      (or name nobody))
    (phony-defun voxmacs-test-ring ("ring" voxmacs-test-callee "please") :interactive t
      (insert "(" voxmacs-test-callee ")"))
    (phony-define-open-rule voxmacs-test-fruit)
    (phony-defun voxmacs-test-apple "apple" :contributes-to voxmacs-test-fruit "apple")
    (phony-defun voxmacs-test-pear ("pear" "tree") :contributes-to voxmacs-test-fruit "pear")
    (phony-defun voxmacs-test-plant ("plant" voxmacs-test-fruit) :interactive t
      (insert voxmacs-test-fruit))
    (phony-defun voxmacs-test-many ("many" (_a (| "a" "b" "c" "d" "e" "f" "g" "h")) (_b (| "a" "b" "c" "d" "e" "f" "g" "h"))
                                    (_c (| "a" "b" "c" "d" "e" "f" "g" "h")) (last (| "a" "b" "c" "d" "e" "f" "g" "h")))
      :interactive t
      (insert last)))
  "The user's phony rules of `voxmacs-test-with-user-rules'.")

(ert-deftest voxmacs-vocabulary-rule-with-nested-alternatives ()
  "A voxmacs rule's nested alternatives become a rule of their own."
  (unwind-protect
      (progn
        (eval '(voxmacs-rule test-nested (awake) ("pick" (| "up" ("down" "low")))) t)
        (let* ((rules (alist-get 'awake (alist-get 'rules (voxmacs-phony-vocabulary (voxmacs-compat-grammar)))))
               (alternatives (cdr (assoc "test-nested" rules))))
          (should (equal (length alternatives) 1))
          (should (string-match "\\`pick <\\([^>]+\\)>\\'" (aref alternatives 0)))
          (should (equal (cdr (assoc (match-string 1 (aref alternatives 0)) rules)) ["up" "down low"]))))
    (phony-remove-rule 'voxmacs-test-nested)))

(ert-deftest voxmacs-vocabulary-refuses-alternatives-named-alike ()
  (unwind-protect
      (progn
        (eval '(voxmacs-rule test-clash (awake) ("pick" (| "up" "down") (| "left" "right"))) t)
        (cl-letf (((symbol-function 'voxmacs-phony--rule-name) (lambda (prefix _) (concat prefix "same"))))
          (should-error (voxmacs-phony-vocabulary (voxmacs-compat-grammar)))))
    (phony-remove-rule 'voxmacs-test-clash)))

(ert-deftest voxmacs-vocabulary-slot-has-its-dictionarys-words ()
  (let ((defined (phony-dictionary-alist 'voxmacs-action)))
    (unwind-protect
        (progn
          (phony-set-dictionary-alist 'voxmacs-action (append defined '(("zork" . "zork"))))
          (should (equal (cdr (assoc "action" (alist-get 'slots (voxmacs-phony-vocabulary (voxmacs-phony-grammar)))))
                         (vconcat (mapcar #'car defined) '("zork")))))
      (phony-set-dictionary-alist 'voxmacs-action defined))))

(ert-deftest voxmacs-vocabulary-sent-has-a-changed-dictionarys-words ()
  "Without voxmacs as phony's engine too."
  (let ((defined (phony-dictionary-alist 'voxmacs-action)))
    (voxmacs-grammar-vocabulary)
    (unwind-protect
        (progn
          (phony-set-dictionary-alist 'voxmacs-action (append defined '(("zork" . "zork"))))
          (should (member "zork" (alist-get 'action (alist-get 'slots (voxmacs-grammar-vocabulary))))))
      (phony-set-dictionary-alist 'voxmacs-action defined))))

(ert-deftest voxmacs-vocabulary-rules-are-said-in-phonys-own-parse ()
  "A user's rule taking one is parsed with no vocabulary's modes on, as
phony and its other engines parse it."
  (unwind-protect
      (progn
        (phony-defun voxmacs-test-repeat ("repeat" (_n voxmacs-number)) :interactive t nil)
        (should (voxmacs-compat-parse-rule '("repeat" "twenty" "three") 'voxmacs-test-repeat
                                           (voxmacs-compat-grammar '(voxmacs)))))
    (phony-remove-rule 'voxmacs-test-repeat)))

(ert-deftest voxmacs-vocabulary-keeps-its-words-when-a-users-rule-is-parsed ()
  "A slot's words said otherwise, at runtime or renamed, stay out of it."
  (let ((before (voxmacs-phony-vocabulary (voxmacs-phony-grammar)))
        (voxmacs-spoken-forms '(("chuck" . "toss"))))
    (unwind-protect
        (progn
          (voxmacs-grammar-set-runtime-slot "symbol" '("zork"))
          (phony-defun voxmacs-test-throw ("throw" (_action voxmacs-action) (_symbol voxmacs-symbol)) :interactive t nil)
          (should (voxmacs-grammar-parse-user 'voxmacs-test-throw "throw toss zork" 'awake))
          (should (equal (voxmacs-phony-vocabulary (voxmacs-phony-grammar)) before)))
      (phony-remove-rule 'voxmacs-test-throw)
      (voxmacs-grammar-unset-runtime-slots '("symbol")))))

(ert-deftest voxmacs-vocabulary-leaves-out-a-disabled-modules-version ()
  (phony-define-module voxmacs-test-module)
  (unwind-protect
      (let ((inhibit-message t)
            (kind (lambda () (assoc "kind" (alist-get 'dictation (alist-get 'rules (voxmacs-phony-vocabulary (voxmacs-phony-grammar))))))))
        (eval '(voxmacs-rule kind (dictation) :role "scope" :versioned t :module voxmacs-test-module scope) t)
        (should-not (funcall kind))
        (phony-enable-module 'voxmacs-test-module)
        (should (equal (funcall kind) '("kind" . ["<scope>"]))))
    (let ((inhibit-message t)) (phony-disable-module 'voxmacs-test-module))
    (phony-remove-rule 'voxmacs-kind@dictation)))

(defmacro voxmacs-test-with-user-rules (&rest body)
  "Run BODY with `voxmacs-test-user-rules' given to the voxmacs engine,
their order noted as while voxmacs is phony's engine."
  (declare (indent 0))
  `(let ((tracked (voxmacs-compat-track-order t)))
     (unwind-protect
         (progn
           (mapc (lambda (form) (eval form t)) voxmacs-test-user-rules)
           (voxmacs-grammar-sync-user (voxmacs-compat-grammar))
           ,@body)
       (dolist (form (reverse voxmacs-test-user-rules))
         (phony-remove-rule (cadr form)))
       (voxmacs-compat-track-order tracked)
       (voxmacs-grammar-set-user-commands nil))))

(defun voxmacs-test-user-vocabulary ()
  "What the helper hears of `voxmacs-test-user-rules': the awake
vocabulary's templates, rules and slots that the user's rules add."
  (voxmacs-test-with-user-rules
    (let* ((all (voxmacs-grammar-protocol-vocabulary 'awake))
           (own (let ((voxmacs-grammar--user-commands nil)
                      (voxmacs-grammar--user-rules nil)
                      (voxmacs-grammar--user-slots nil))
                  (voxmacs-grammar-protocol-vocabulary 'awake)))
           (added (lambda (key)
                    (seq-remove (lambda (entry) (assq (car entry) (alist-get key own))) (alist-get key all)))))
      `((schema . 1)
        (templates . ,(vconcat (seq-difference (alist-get 'templates all) (alist-get 'templates own))))
        (lists . ,(funcall added 'lists))
        (rules . ,(funcall added 'rules))))))

(defconst voxmacs-test-user-vocabulary-file
  (expand-file-name "../../testdata/user-rules.json" (file-name-directory (or load-file-name buffer-file-name)))
  "`voxmacs-test-user-vocabulary' as JSON, which the Go tests read.")

(defun voxmacs-test-write-user-vocabulary ()
  "Write `voxmacs-test-user-vocabulary-file'."
  (with-temp-file voxmacs-test-user-vocabulary-file
    (insert (voxmacs-phony--json (voxmacs-test-user-vocabulary) 0) "\n")))

(ert-deftest voxmacs-user-vocabulary-file-is-current ()
  "testdata/user-rules.json is what tools/user-rules-export.sh writes now."
  (should (equal (with-temp-buffer
                   (insert (voxmacs-phony--json (voxmacs-test-user-vocabulary) 0) "\n")
                   (buffer-string))
                 (with-temp-buffer
                   (insert-file-contents voxmacs-test-user-vocabulary-file)
                   (buffer-string)))))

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

(define-minor-mode voxmacs-test-snake-mode "For tests.")

(ert-deftest voxmacs-user-phony-rule-is-said-only-where-it-is-interactive ()
  ;; Elsewhere its words are voxmacs's.
  (phony-defun voxmacs-test-chuck "chuck air" :interactive voxmacs-test-snake-mode (insert "_"))
  (unwind-protect
      (progn
        (voxmacs-grammar-sync-user (voxmacs-compat-grammar))
        (voxmacs-test-at "alpha bravo\n" "bravo"
          (voxmacs-test-from-timer "chuck air")
          (should (equal (buffer-string) "bravo\n"))
          (voxmacs-test-snake-mode 1)
          (voxmacs-test-from-timer "chuck air")
          (should (equal (buffer-string) "_bravo\n"))))
    (phony-remove-rule 'voxmacs-test-chuck)
    (voxmacs-grammar-set-user-commands nil)))

(ert-deftest voxmacs-user-phony-rule-error-stops-the-chain ()
  (voxmacs-test-with-user-rules
    (phony-defun voxmacs-test-fail "fail now" :interactive t (error "Boom"))
    (voxmacs-grammar-sync-user (voxmacs-compat-grammar))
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
    (should (equal (mapcar #'car (voxmacs-parse-chain "greet bob then greet sue ellen" 'awake))
                   '("greet bob" "greet sue ellen")))
    (voxmacs-test-at "alpha bravo\n" "bravo"
      (voxmacs-test-from-timer "greet bob greet sue ellen")
      (should (equal (buffer-string) "alpha hello Bobhello Sue Ellenbravo\n")))))

(ert-deftest voxmacs-user-phony-rule-is-sent-to-the-helper ()
  (voxmacs-test-with-user-rules
    (let ((vocabulary (voxmacs-grammar-protocol-vocabulary 'awake)))
      (should (equal (seq-find (lambda (tm) (equal (alist-get 'id tm) "greet <user-voxmacs-test-friend>"))
                               (alist-get 'templates vocabulary))
                     '((id . "greet <user-voxmacs-test-friend>") (text . "greet <user-voxmacs-test-friend>"))))
      (should (equal (alist-get 'user-voxmacs-test-friend (alist-get 'lists vocabulary)) ["bob" "sue ellen"])))
    (phony-dictionary-put "al" 'voxmacs-test-friend "Al")
    (voxmacs-grammar-sync-user-dictionaries (voxmacs-compat-grammar))
    (should (member "al" (cdr (assoc "user-voxmacs-test-friend" (voxmacs-grammar-slots)))))))

(ert-deftest voxmacs-user-phony-rule-only-runs-awake ()
  (voxmacs-test-with-user-rules
    (with-temp-buffer
      (should-not (voxmacs-parse "greet sue ellen" 'asleep))
      (should (equal (voxmacs-parse "greet sue ellen" 'dictation)
                     '(:command "prose" :text "greet sue ellen")))
      (should (equal (buffer-string) "")))))

(ert-deftest voxmacs-user-phony-rule-takes-free-words-anywhere ()
  (voxmacs-test-with-user-rules
    (voxmacs-test-at "alpha bravo\n" "bravo"
      (voxmacs-test-from-timer "echo banana twice" "hunt the cat backward")
      (should (equal (buffer-string) "alpha bananabanana<the cat>bravo\n")))))

(ert-deftest voxmacs-user-phony-rule-takes-free-words-in-optional-parts-and-rules ()
  (voxmacs-test-with-user-rules
    (voxmacs-test-at "alpha bravo\n" "bravo"
      (voxmacs-test-from-timer "maybe done" "maybe the cat done" "ring call sue please" "ring nobody please")
      (should (equal (buffer-string) "alpha [][the cat](sue)(nobody)bravo\n")))))

(ert-deftest voxmacs-user-phony-rule-using-another-runs ()
  (voxmacs-test-with-user-rules
    (voxmacs-test-at "alpha bravo\n" "bravo"
      (voxmacs-test-from-timer "twice greet bob")
      (should (equal (buffer-string) "alpha hello Bobbravo\n")))))

(ert-deftest voxmacs-user-phony-rule-takes-a-number ()
  (voxmacs-test-with-user-rules
    (voxmacs-test-at "alpha bravo\n" "bravo"
      (voxmacs-test-from-timer "stars twenty three")
      (should (equal (buffer-string) (concat "alpha " (make-string 23 ?*) "bravo\n"))))))

(ert-deftest voxmacs-user-phony-rule-takes-an-open-rule ()
  (voxmacs-test-with-user-rules
    (voxmacs-test-at "alpha bravo\n" "bravo"
      (voxmacs-test-from-timer "plant apple" "plant pear tree")
      (should (equal (buffer-string) "alpha applepearbravo\n")))))

(ert-deftest voxmacs-user-phony-rule-repeats ()
  (voxmacs-test-with-user-rules
    (voxmacs-test-at "alpha bravo\n" "bravo"
      (voxmacs-test-from-timer "ticks tick" (concat "ticks" (apply #'concat (make-list 20 " tick")))
                               "pause now" "pause tick tick now")
      (should (equal (buffer-string) (concat "alpha " (make-string 21 ?.) "02bravo\n"))))))

(ert-deftest voxmacs-user-phony-rule-with-many-alternatives-runs ()
  (voxmacs-test-with-user-rules
    (voxmacs-test-at "alpha bravo\n" "bravo"
      (voxmacs-test-from-timer "many h g f e")
      (should (equal (buffer-string) "alpha ebravo\n")))))

(ert-deftest voxmacs-recursive-user-phony-rule-is-left-out ()
  "phony refuses to export a recursive rule; voxmacs leaves it out too."
  (unwind-protect
      (progn
        (phony-defun voxmacs-test-loop ("loop" (? voxmacs-test-loop)) :interactive t
          (ignore voxmacs-test-loop))
        (let ((grammar (voxmacs-compat-grammar)))
          (voxmacs-grammar--refresh-user grammar)
          (should-not (seq-some (lambda (tm) (string-prefix-p "loop" tm))
                                (voxmacs-test-sent-templates 'awake)))
          (should (equal (plist-get (voxmacs-parse "chuck air" 'awake) :action) "chuck"))
          (should (seq-some (lambda (m) (string-search "voxmacs-test-loop" m))
                            (voxmacs-parse-user-warnings grammar)))))
    (phony-remove-rule 'voxmacs-test-loop)
    (voxmacs-grammar-set-user-commands nil)))

(ert-deftest voxmacs-batch-export-warns-of-left-out-rules ()
  "Without the rest of voxmacs, as phony's batch export loads it."
  (let ((check '(progn
                  (phony-defun voxmacs-test-loop ("loop" (? voxmacs-test-loop)) :interactive t
                    (ignore voxmacs-test-loop))
                  (prin1 (voxmacs-phony-left-out (voxmacs-compat-grammar))))))
    (with-temp-buffer
      (apply #'call-process (expand-file-name invocation-name invocation-directory) nil t nil
             (append '("-Q" "-batch") (mapcan (lambda (dir) (list "-L" dir)) load-path)
                     (list "-l" "voxmacs-phony" "--eval" (prin1-to-string check))))
      (should (string-search "voxmacs leaves out `voxmacs-test-loop'" (buffer-string))))))

(ert-deftest voxmacs-overlap-warnings-are-quick-for-many-user-rules ()
  (let ((rules (cl-loop for i below 200 collect (intern (format "voxmacs-test-many-%d" i)))))
    (unwind-protect
        (progn
          (cl-loop for rule in rules for i from 0
                   do (eval `(phony-defun ,rule ("take" ,(format "frob%d" i)
                                                ,@(make-list 6 '(| "air" "bat" "cap" "drum" "each" "fine")))
                               :interactive t t)
                            t))
          (phony-defun voxmacs-test-take ("take" (| "air" "bat")) :interactive t t)
          (let ((start (float-time)))
            (should (seq-some (lambda (m) (string-search "voxmacs-test-take" m))
                              (voxmacs-parse-user-warnings (voxmacs-compat-grammar))))
            ;; About 1 s on a fast machine; the slowest CI runner is 3x slower.
            (should (< (- (float-time) start) 20))))
      (mapc #'phony-remove-rule (cons 'voxmacs-test-take rules))
      (voxmacs-grammar-set-user-commands nil))))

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

(defmacro voxmacs-test-with-frob (&rest body)
  "Run BODY with the user's command frob, which upcases its targets."
  (declare (indent 0))
  `(unwind-protect
       (progn
         (phony-defun voxmacs-test-frob ("frob" (target voxmacs-target)) :interactive t
           (dolist (region (voxmacs-regions target)) (upcase-region (car region) (cdr region))))
         (voxmacs-grammar-sync-user (voxmacs-compat-grammar))
         ,@body)
     (phony-remove-rule 'voxmacs-test-frob)
     (voxmacs-grammar-set-user-commands nil)))

(ert-deftest voxmacs-user-phony-rule-on-targets ()
  (voxmacs-test-with-frob
    (should (seq-contains-p (voxmacs-test-sent-templates 'awake) "frob <target>"))
    (voxmacs-test-at "alpha bravo charlie\n" "charlie"
      (voxmacs-test-from-timer "frob air")
      (should (equal (buffer-string) "ALPHA bravo charlie\n"))
      (voxmacs-test-from-timer "scratch that")
      (should (equal (buffer-string) "alpha bravo charlie\n"))
      (voxmacs-test-from-timer "frob air and blue bomb")
      (should (equal (buffer-string) "ALPHA BRAVO charlie\n")))))

(ert-deftest voxmacs-user-phony-rule-on-a-missing-target-is-refused ()
  (voxmacs-test-with-frob
    (voxmacs-test-at "alpha bravo\n" "bravo"
      (let (messages)
        (cl-letf (((symbol-function 'message)
                   (lambda (fmt &rest args) (when fmt (push (apply #'format fmt args) messages)))))
          (voxmacs-test-from-timer "frob red cap then chuck air"))
        (should (member "voxmacs: no red hat on cap (command 1 of 2; 1 dropped)" messages)))
      (should (equal (buffer-string) "alpha bravo\n")))))

(ert-deftest voxmacs-user-phony-rules-use-the-cursorless-api ()
  "Users' commands on targets as Cursorless's Talon API writes them, each
one voice command."
  (unwind-protect
      (progn
        (phony-defun voxmacs-test-parrot ("parrot" (target voxmacs-target)) :interactive t
          (insert "<" (voxmacs-get-text target) ">"))
        (phony-defun voxmacs-test-count ("count" (target voxmacs-target)) :interactive t
          (insert (format "%d" (length (voxmacs-get-text-list target)))))
        (phony-defun voxmacs-test-scrap ("scrap" (target voxmacs-target)) :interactive t
          (voxmacs-command "chuck" target))
        (phony-defun voxmacs-test-stamp ("stamp" (destination voxmacs-destination)) :interactive t
          (voxmacs-insert destination "!"))
        (phony-defun voxmacs-test-shout ("shout" (target voxmacs-target)) :interactive t
          (voxmacs-reformat target "all cap")
          (voxmacs-insert (list :position "after" :target target) "?"))
        (voxmacs-grammar-sync-user (voxmacs-compat-grammar))
        (should (seq-contains-p (voxmacs-test-sent-templates 'awake)
                                "stamp <position> <target>"))
        (voxmacs-test-at "alpha bravo charlie\n" "charlie"
          (voxmacs-test-from-timer "parrot air and blue bomb" "count air and blue bomb")
          (should (equal (buffer-string) "alpha bravo <alpha bravo>2charlie\n"))
          (voxmacs-test-from-timer "scrap blue bomb")
          (should (equal (buffer-string) "alpha <alpha bravo>2charlie\n"))
          (voxmacs-test-from-timer "scratch that")
          (should (equal (buffer-string) "alpha bravo <alpha bravo>2charlie\n"))
          (voxmacs-test-from-timer "stamp after air")
          (should (equal (buffer-string) "alpha ! bravo <alpha bravo>2charlie\n"))
          (voxmacs-test-from-timer "shout blue bomb")
          (should (equal (buffer-string) "alpha ! BRAVO ? <alpha bravo>2charlie\n"))
          (voxmacs-test-from-timer "scratch that")
          (should (equal (buffer-string) "alpha ! bravo <alpha bravo>2charlie\n"))))
    (dolist (rule '(voxmacs-test-parrot voxmacs-test-count voxmacs-test-scrap voxmacs-test-stamp voxmacs-test-shout))
      (phony-remove-rule rule))
    (voxmacs-grammar-set-user-commands nil)))

(ert-deftest voxmacs-user-phony-rules-undo-and-redo ()
  (unwind-protect
      (progn
        (phony-defun voxmacs-test-oops "oops" :interactive t (voxmacs-undo))
        (phony-defun voxmacs-test-again "again" :interactive t (voxmacs-redo))
        (voxmacs-grammar-sync-user (voxmacs-compat-grammar))
        (voxmacs-test-at "alpha bravo charlie\n" "charlie"
          (voxmacs-test-from-timer "chuck air" "chuck blue bomb" "oops")
          (should (equal (buffer-string) "bravo charlie\n"))
          (voxmacs-test-from-timer "again")
          (should (equal (buffer-string) "charlie\n"))
          (voxmacs-test-from-timer "oops" "oops")
          (should (equal (buffer-string) "alpha bravo charlie\n"))))
    (dolist (rule '(voxmacs-test-oops voxmacs-test-again))
      (phony-remove-rule rule))
    (voxmacs-grammar-set-user-commands nil)))

(ert-deftest voxmacs-scratch-in-a-user-commands-prompt-undoes-the-prompts-command ()
  (let ((answer (lambda ()
                  (voxmacs-test-from-timer "say beta" "scratch that")
                  (setq unread-command-events (append unread-command-events '(?\r))))))
    (unwind-protect
        (progn
          (phony-defun voxmacs-test-ask "ask me" :interactive t (insert (read-string "word: ")))
          (voxmacs-grammar-sync-user (voxmacs-compat-grammar))
          (voxmacs-test-at "alpha bravo charlie\n" "charlie"
            (voxmacs-test-from-timer "chuck air")
            (add-hook 'minibuffer-setup-hook answer 90)
            (voxmacs-test-from-timer "ask me")
            (should (equal (buffer-string) "bravo charlie\n"))))
      (remove-hook 'minibuffer-setup-hook answer)
      (phony-remove-rule 'voxmacs-test-ask)
      (voxmacs-grammar-set-user-commands nil))))

(ert-deftest voxmacs-user-phony-rule-overrides-voxmacs-words ()
  "A user's command taking a voxmacs command's words runs instead of it,
with a warning naming both; one with words of its own has none."
  (unwind-protect
      (progn
        (phony-define-dictionary voxmacs-test-hat '(("air" . "air") ("bomb" . "bomb")))
        (phony-defun voxmacs-test-take ("take" voxmacs-test-hat) :interactive t
          (insert "took " voxmacs-test-hat))
        (phony-defun voxmacs-test-own "frobnicate wildly" :interactive t (insert "own"))
        (voxmacs-grammar-sync-user (voxmacs-compat-grammar))
        (voxmacs-test-at "alpha bravo\n" "bravo"
          (voxmacs-test-from-timer "take air")
          (should (equal (buffer-string) "alpha took airbravo\n")))
        (let (messages)
          (cl-letf (((symbol-function 'display-warning)
                     (lambda (type message &rest _) (when (eq type 'voxmacs) (push message messages)))))
            (voxmacs-grammar-sync-user (voxmacs-compat-grammar) t))
          (should (member "`voxmacs-test-take' takes the words of voxmacs's `take', \"take air\", and runs instead of it"
                          messages))
          (should-not (seq-some (lambda (m) (string-search "voxmacs-test-own" m)) messages))))
    (dolist (rule '(voxmacs-test-take voxmacs-test-own voxmacs-test-hat))
      (phony-remove-rule rule))
    (voxmacs-grammar-set-user-commands nil)))

(defmacro voxmacs-test-with-mode (&rest body)
  "Run BODY with `voxmacs-mode' on, its helper not started."
  (declare (indent 0))
  `(cl-letf (((symbol-function 'voxmacs--stop) #'ignore))
     (unwind-protect
         (progn (voxmacs-mode 1) ,@body)
       (voxmacs-mode -1))))

(ert-deftest voxmacs-provides-phony-stdlib-interfaces ()
  "A user's rule taking phony-stdlib's letter or ordinal is said with
voxmacs's words while voxmacs is phony's engine, and with phony-stdlib's
after."
  (unwind-protect
      (progn
        (phony-defun voxmacs-test-spell ("monogram" letter) :interactive t (insert letter))
        (phony-defun voxmacs-test-rank ("rank" ordinal) :interactive t (insert (format "%d" ordinal)))
        (voxmacs-test-with-mode
          (voxmacs-test-at "alpha bravo\n" "bravo"
            (voxmacs-test-from-timer "monogram bomb" "rank twelfth")
            (should (equal (buffer-string) "alpha b12bravo\n"))
            (should (seq-contains-p (voxmacs-test-sent-templates 'awake)
                                    "monogram <letter>"))))
        (should (voxmacs-compat-parse-rule '("monogram" "bat") 'voxmacs-test-spell (voxmacs-compat-grammar)))
        (should-not (voxmacs-compat-parse-rule '("monogram" "bomb") 'voxmacs-test-spell (voxmacs-compat-grammar))))
    (phony-remove-rule 'voxmacs-test-spell)
    (phony-remove-rule 'voxmacs-test-rank)))

(ert-deftest voxmacs-user-letter-provider-wins ()
  (unwind-protect
      (progn
        (phony-define-dictionary voxmacs-test-letters :provides letter '(("alef" . ?a)))
        (phony-defun voxmacs-test-spell ("monogram" letter) :interactive t (insert letter))
        (voxmacs-test-with-mode
          (voxmacs-test-at "alpha bravo\n" "bravo"
            (voxmacs-test-from-timer "monogram alef")
            (should (equal (buffer-string) "alpha abravo\n"))
            (should-not (voxmacs-parse "monogram air" 'awake)))))
    (phony-remove-rule 'voxmacs-test-spell)
    (phony-remove-rule 'voxmacs-test-letters)))

(defun voxmacs-test-phony-idle ()
  "Run the idle timers phony has set, as when Emacs goes idle."
  (dolist (timer (copy-sequence timer-idle-list))
    (let ((function (timer--function timer)))
      (when (and (symbolp function) (string-prefix-p "phony-" (symbol-name function)))
        (timer-event-handler timer)))))

(ert-deftest voxmacs-phony-export-says-user-rules-and-new-words ()
  "phony's export gives voxmacs the user's rules, and a word added to their
dictionary is heard on the next sync."
  (unwind-protect
      (voxmacs-test-with-mode
        (phony-define-dictionary voxmacs-test-pal '(("ann" . "Ann")))
        (phony-defun voxmacs-test-hail ("hail" voxmacs-test-pal) :interactive t (insert voxmacs-test-pal))
        (voxmacs-test-phony-idle)
        (should (seq-contains-p (voxmacs-test-sent-templates 'awake)
                                "hail <user-voxmacs-test-pal>"))
        (phony-dictionary-put "zed" 'voxmacs-test-pal "Zed")
        (voxmacs-test-phony-idle)
        (should (member "zed" (cdr (assoc "user-voxmacs-test-pal" (voxmacs-grammar-slots))))))
    (phony-remove-rule 'voxmacs-test-hail)
    (phony-remove-rule 'voxmacs-test-pal)
    (voxmacs-grammar-set-user-commands nil)))

(ert-deftest voxmacs-user-rules-chain-with-free-words ()
  (voxmacs-test-with-user-rules
    (should (equal (mapcar #'car (voxmacs-parse-chain "greet bob hunt the cat backward" 'awake))
                   '("greet bob" "hunt the cat backward")))
    (voxmacs-test-at "alpha bravo\n" "bravo"
      (voxmacs-test-from-timer "greet bob hunt the cat backward")
      (should (equal (buffer-string) "alpha hello Bob<the cat>bravo\n")))))

(ert-deftest voxmacs-user-rules-keep-their-order-after-one-is-removed ()
  (let ((names '(voxmacs-test-one voxmacs-test-two voxmacs-test-three))
        (ours (lambda ()
                (seq-filter (lambda (template) (string-prefix-p "zork " template))
                            (voxmacs-test-sent-templates 'awake)))))
    (unwind-protect
        (voxmacs-test-with-mode
          (phony-defun voxmacs-test-one "zork one" :interactive t t)
          (phony-defun voxmacs-test-two "zork two" :interactive t t)
          (phony-remove-rule 'voxmacs-test-one)
          (phony-defun voxmacs-test-three "zork three" :interactive t t)
          (voxmacs-grammar-sync-user (voxmacs-compat-grammar))
          (should (equal (funcall ours) '("zork two" "zork three")))
          (phony-defun voxmacs-test-one "zork one" :interactive t t)
          (voxmacs-grammar-sync-user (voxmacs-compat-grammar))
          (should (equal (funcall ours) '("zork two" "zork three" "zork one"))))
      (mapc #'phony-remove-rule names)
      (voxmacs-grammar-set-user-commands nil))))

(ert-deftest voxmacs-user-rules-with-the-same-words-run-in-their-modes ()
  (unwind-protect
      (progn
        (phony-defun voxmacs-test-text-run "zork run" :interactive text-mode (insert "text"))
        (phony-defun voxmacs-test-prog-run "zork run" :interactive prog-mode (insert "prog"))
        (voxmacs-grammar-sync-user (voxmacs-compat-grammar))
        (voxmacs-test-at "x\n" "\n"
          (prog-mode)
          (voxmacs-test-from-timer "zork run")
          (text-mode)
          (voxmacs-test-from-timer "zork run")
          (should (equal (buffer-string) "xprogtext\n"))))
    (phony-remove-rule 'voxmacs-test-text-run)
    (phony-remove-rule 'voxmacs-test-prog-run)
    (voxmacs-grammar-set-user-commands nil)))

(ert-deftest voxmacs-user-rule-warnings-without-the-helper-are-quick ()
  "With no user rule to check, or no helper to check with, the warnings
need no parse."
  (let ((start (float-time)))
    (should-not (voxmacs-parse-user-overlaps nil))
    (should (< (- (float-time) start) 1)))
  (unwind-protect
      (progn
        (phony-defun voxmacs-test-hail "hail chuck air" :interactive t t)
        (let ((voxmacs-parse-program "/nonexistent/voiced")
              (voxmacs-helper-program nil))
          (should-not (voxmacs-parse-user-warnings (voxmacs-compat-grammar)))))
    (phony-remove-rule 'voxmacs-test-hail)
    (voxmacs-grammar-set-user-commands nil)))

(ert-deftest voxmacs-user-rule-follows-mode-changes ()
  (unwind-protect
      (with-temp-buffer
        (phony-defun voxmacs-test-prose "zork prose" :interactive text-mode (insert "prose"))
        (text-mode)
        (voxmacs-grammar-sync-user (voxmacs-compat-grammar))
        (should (plist-get (voxmacs-parse "zork prose" 'awake) :phony))
        (fundamental-mode)
        (should-not (plist-get (voxmacs-parse "zork prose" 'awake) :phony))
        (text-mode)
        (should (plist-get (voxmacs-parse "zork prose" 'awake) :phony)))
    (phony-remove-rule 'voxmacs-test-prose)
    (voxmacs-grammar-set-user-commands nil)))

(ert-deftest voxmacs-user-rule-named-as-a-voxmacs-rule-was-is-the-users ()
  "It stays out of voxmacs's vocabulary file."
  (unwind-protect
      (progn
        (voxmacs-compat-define 'voxmacs-test-mine (voxmacs-compat-rule-properties 'voxmacs-awake/action-target) 'voxmacs)
        (phony-defun voxmacs-test-mine "zork mine" :interactive t t)
        (should-not (string-search "zork mine" (format "%S" (voxmacs-phony-vocabulary (voxmacs-compat-grammar))))))
    (phony-remove-rule 'voxmacs-test-mine)))

(ert-deftest voxmacs-user-rule-naming-an-undefined-rule-is-left-out ()
  (unwind-protect
      (progn
        (phony-define-dictionary voxmacs-test-pal '(("ann" . "Ann")))
        (phony-defun voxmacs-test-hail ("hail" voxmacs-test-pal) :interactive t (insert voxmacs-test-pal))
        (phony-remove-rule 'voxmacs-test-pal)
        (voxmacs-test-with-mode
          (voxmacs-test-phony-idle)
          (should (voxmacs-parse "chuck air" 'awake))
          (should (seq-find (lambda (warning) (string-search "voxmacs-test-pal" warning))
                            (voxmacs-parse-user-warnings (voxmacs-compat-grammar))))))
    (phony-remove-rule 'voxmacs-test-hail)
    (voxmacs-grammar-set-user-commands nil)))

(ert-deftest voxmacs-user-rule-anchored-at-the-end-keeps-the-chain-rules ()
  (unwind-protect
      (progn
        (phony-defun voxmacs-test-end "zork end" :interactive t :anchor-end t t)
        (voxmacs-grammar-sync-user (voxmacs-compat-grammar))
        (should (equal (mapcar #'car (voxmacs-parse-chain "chuck air zork end" 'awake))
                       '("chuck air" "zork end")))
        (should-not (equal (mapcar #'car (voxmacs-parse-chain "say hello there zork end" 'awake))
                           '("say hello there" "zork end"))))
    (phony-remove-rule 'voxmacs-test-end)
    (voxmacs-grammar-set-user-commands nil)))

(ert-deftest voxmacs-user-rule-anchored-at-the-beginning-only-starts-a-chain ()
  (unwind-protect
      (progn
        (phony-defun voxmacs-test-begin "zork begin" :interactive t :anchor-beginning t t)
        (voxmacs-grammar-sync-user (voxmacs-compat-grammar))
        (should (equal (mapcar #'car (voxmacs-parse-chain "zork begin chuck air" 'awake))
                       '("zork begin" "chuck air")))
        (should-not (voxmacs-parse-chain "chuck air zork begin" 'awake)))
    (phony-remove-rule 'voxmacs-test-begin)
    (voxmacs-grammar-set-user-commands nil)))

(ert-deftest voxmacs-parsing-leaves-phonys-own-parsing-as-it-was ()
  "voxmacs ignores case, phony's own parse does not; dictionary words said
in another case match either way they were first parsed."
  (voxmacs-test-with-mode
    (voxmacs-test-with-user-rules
      (voxmacs-test-phony-idle)
      (with-temp-buffer
        (phony-evaluate "greet Bob")
        (should (equal (buffer-string) "hello Bob")))
      (should (equal (mapcar #'car (voxmacs-parse-chain "greet bob" 'awake)) '("greet bob")))
      (with-temp-buffer
        (should-not (phony-evaluate "greet bob"))
        (should (equal (buffer-string) ""))))))

(provide 'voxmacs-phony-test)
