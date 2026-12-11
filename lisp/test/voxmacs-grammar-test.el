;;; voxmacs-grammar-test.el --- Parser tests -*- lexical-binding: t -*-

(require 'ert)
(require 'voxmacs-test-helpers)

(defconst voxmacs-test--conformance
  (expand-file-name "../grammar/conformance.json" voxmacs-grammar--lisp-dir))

(defun voxmacs-test--expect->modifier (m)
  (let-alist m
    (append (list :type .type)
            (when .scope (list :scope .scope))
            (when .index (list :index .index))
            (when .to (list :to .to :range .range))
            (when .offset (list :offset .offset))
            (when .count (list :count .count))
            (when .every (list :every t))
            (when .char (list :char .char)))))

(defun voxmacs-test--expect->target (expect)
  (let-alist expect
    (if .items
        (list :items (mapcar #'voxmacs-test--expect->target .items))
      (append (list :modifiers (mapcar #'voxmacs-test--expect->modifier .modifiers))
              (cond (.literal (list :literal .literal))
                    (.search (append (list :search .search) (when .backward '(:backward t))))
                    (.mark (append (list :mark .mark) (when .number (list :number .number)) (when .letter (list :letter .letter))))
                    (t (append (list :color .color :letter .letter) (when .shape (list :shape .shape)))))
              (when .window (list :window .window))
              (when .end (list :range .range :end (voxmacs-test--expect->target .end)))))))

(defun voxmacs-test--expect->plist (expect)
  (let ((fields (mapcan (lambda (k)
                          (when-let* ((v (alist-get (intern (substring (symbol-name k) 1)) expect)))
                            (list k v)))
                        voxmacs-grammar--fields)))
    (cond
     ((null expect) nil)
     ((alist-get 'command expect) (cons :command (cons (alist-get 'command expect) fields)))
     (t (append (list :action (alist-get 'action expect))
                (voxmacs-test--expect->target expect)
                fields
                (when-let* ((dest (alist-get 'destination expect)))
                  (list :destination (voxmacs-test--expect->target dest))))))))

(defun voxmacs-test--conformance-expected (case)
  "What `voxmacs-parse' gives for CASE: its commands, the command that
throws the utterance away when it was dropped, then the command that
sleeps or wakes here when the helper's state changes."
  (let-alist case
    (let ((commands (append (when .expect (list (voxmacs-test--expect->plist .expect)))
                            (mapcar #'voxmacs-test--expect->plist .then)
                            (when .dropped '((:command "cancel cancel")))
                            (pcase .state
                              ("asleep" '((:command "sleep now")))
                              ("awake" '((:command "wake")))))))
      (when commands
        (append (car commands) (when (cdr commands) (list :then (cdr commands))))))))

(ert-deftest voxmacs-grammar-conformance ()
  (let* ((conf (json-parse-string
                (with-temp-buffer (insert-file-contents voxmacs-test--conformance) (buffer-string))
                :object-type 'alist :array-type 'list :null-object nil))
         (saved (copy-alist voxmacs-grammar--runtime-slots))
         (voxmacs-grammar-custom-plural-function
          (lambda (plural) (alist-get (intern plural) (alist-get 'custom_plurals conf)))))
    (unwind-protect
        (progn
          (pcase-dolist (`(,name . ,words) (alist-get 'runtime_slots conf))
            (voxmacs-grammar-set-runtime-slot (symbol-name name) words))
          (dolist (c (alist-get 'cases conf))
            (let-alist c
              (let ((shared (copy-alist voxmacs-grammar--runtime-slots)))
                (pcase-dolist (`(,name . ,words) .slots)
                  (voxmacs-grammar-set-runtime-slot (symbol-name name) words))
                (should (equal (list .vocabulary .input (voxmacs-parse .input (intern .vocabulary)))
                               (list .vocabulary .input
                                     (voxmacs-test--conformance-expected c))))
                (when .slots
                  (setq voxmacs-grammar--runtime-slots shared)
                  (voxmacs-grammar-set-runtime-slot "emacs" (cdr (assoc "emacs" shared))))))))
      (setq voxmacs-grammar--runtime-slots saved)
      (voxmacs-grammar-set-runtime-slot "emacs" (cdr (assoc "emacs" saved))))))

(ert-deftest voxmacs-grammar-builds-the-vocabulary-file ()
  "The vocabulary Emacs builds at load is grammar/vocabulary.json's."
  (should (equal (voxmacs-grammar-vocabulary)
                 (json-parse-string (with-temp-buffer
                                      (insert-file-contents (expand-file-name "../grammar/vocabulary.json" voxmacs-grammar--lisp-dir))
                                      (buffer-string))
                                    :object-type 'alist :array-type 'list))))

(ert-deftest voxmacs-grammar-typed-text-is-emacs-s-now ()
  (let ((voxmacs-typed (cons '("arrow" . "~>") voxmacs-typed)))
    (should (equal (voxmacs-parse "arrow" 'awake) '(:command "typed" :text "~>")))))

(ert-deftest voxmacs-grammar-a-refused-grammar-refuses-each-parse ()
  "A grammar the parser refuses is reported each time it is parsed with,
not taken for words that say nothing."
  (dotimes (_ 2)
    (should-error (voxmacs-parse--ask '("chuck air") 'voxmacs-test-refused '((schema . 99))))))

(ert-deftest voxmacs-grammar-default-color ()
  (should (equal (voxmacs-parse "take bomb" 'awake)
                 '(:action "take" :modifiers nil :color "default" :letter "bomb"))))

(ert-deftest voxmacs-grammar-rejects-partial-and-extra-words ()
  (dolist (s '("chuck blue" "chuck blue air please" "please chuck blue air" "chuck blue air air"))
    (should-not (voxmacs-parse s 'awake))))

(ert-deftest voxmacs-grammar-ambiguous-input-is-rejected ()
  (should-not (voxmacs-parse "chuck blue green air" 'awake))
  (should-not (voxmacs-parse "chuck take air" 'awake)))

(ert-deftest voxmacs-grammar-asleep-accepts-only-wake ()
  (should (equal (voxmacs-parse "wake up" 'asleep) '(:command "wake")))
  (should-not (voxmacs-parse "chuck air" 'asleep))
  (should-not (voxmacs-parse "sleep now" 'asleep)))

(ert-deftest voxmacs-grammar-custom-wake-phrase ()
  (let ((voxmacs-wake-phrase "hey voxmacs"))
    (should (equal (voxmacs-parse "hey voxmacs" 'asleep) '(:command "wake")))
    (should-not (voxmacs-parse "wake up" 'asleep))))

(ert-deftest voxmacs-grammar-letter-chars ()
  (should (eq (voxmacs-grammar-letter-char "air") ?a))
  (should (eq (voxmacs-grammar-letter-char "ram") ?r))
  (should (eq (voxmacs-grammar-letter-char "zone") ?z)))

(ert-deftest voxmacs-grammar-protocol-vocabulary-shape ()
  (let ((awake (json-parse-string (json-serialize (voxmacs-grammar-protocol-vocabulary 'awake))
                                  :object-type 'alist :array-type 'list))
        (dictation (json-parse-string (json-serialize (voxmacs-grammar-protocol-vocabulary 'dictation))
                                      :object-type 'alist :array-type 'list))
        (template (lambda (vocabulary id)
                    (seq-find (lambda (tm) (equal (alist-get 'id tm) id)) (alist-get 'templates vocabulary)))))
    (should (equal (alist-get 'schema awake) 1))
    (should (equal (alist-get 'extensions awake) '("meanings/1")))
    (should (equal (funcall template awake "<action> <target>") '((id . "<action> <target>") (text . "<action> <target>"))))
    ;; The helper hears the sleep words itself.
    (should-not (funcall template awake "{sleep now}"))
    (should (equal (alist-get 'chain (funcall template awake "cancel cancel")) "alone"))
    (should (member "[<chain>] <mark>" (alist-get 'primitive (alist-get 'rules awake))))
    (should (alist-get 'position (alist-get 'lists awake)))
    (should-not (alist-get 'roles (alist-get 'meanings awake)))
    (should (equal (alist-get 'actions (alist-get 'meanings awake))
                   (alist-get 'actions (alist-get 'meanings (voxmacs-grammar-vocabulary)))))
    (dolist (base voxmacs-grammar-base-names)
      (should-not (assq (intern base) (alist-get 'lists awake)))
      (should-not (assq (intern base) (alist-get 'rules awake))))
    (should-not (seq-some (lambda (tm) (not (equal (alist-get 'chain tm) "alone"))) (alist-get 'templates dictation)))))

(ert-deftest voxmacs-grammar-base-names-are-the-shipped-base ()
  (let ((base (json-parse-string (with-temp-buffer
                                   (insert-file-contents (expand-file-name "../helper/base/base.json" voxmacs-grammar--lisp-dir))
                                   (buffer-string))
                                 :object-type 'alist)))
    (should (equal voxmacs-grammar-base-names
                   (sort (cons "wake" (mapcar #'symbol-name (append (mapcar #'car (alist-get 'lists base))
                                                                    (mapcar #'car (alist-get 'rules base)))))
                         #'string<)))))

(ert-deftest voxmacs-grammar-base-change ()
  (should-not (voxmacs-grammar-base-change))
  (let ((voxmacs-spoken-forms '(("air" . "alpha") ("chuck" . "remove") ("cancel cancel" . "never mind")
                                ("then" . "and") ("over" . "done")))
        (voxmacs-wake-phrase "Hey Emacs"))
    (should (equal (voxmacs-grammar-base-change)
                   '((wake . "hey emacs") (rename (air . "alpha")))))))

(ert-deftest voxmacs-grammar-sends-what-a-capture-refers-to ()
  (should (equal (voxmacs-grammar--used '("bring <target> to <spot:destination>")
                                        '(("spot" "<place>") ("place" "here")))
                 '("target" "spot" "place"))))

(ert-deftest voxmacs-grammar-spoken-forms-rename-entries ()
  (let* ((chuck-air (voxmacs-parse "chuck air" 'awake))
         (voxmacs-spoken-forms '(("air" . "alpha") ("chuck" . "remove") ("cap" . "charlie")
                                 ("start of" . "beginning of") ("scratch that" . "undo that")
                                 ("split" . "window") ("sleep now" . "nap time"))))
    (should (equal (voxmacs-parse "remove alpha" 'awake) chuck-air))
    (should-not (voxmacs-parse "chuck alpha" 'awake))
    (should-not (voxmacs-parse "remove air" 'awake))
    (should (equal (plist-get (voxmacs-parse "take beginning of charlie" 'awake) :modifiers)
                   '((:type "start of"))))
    (should (equal (voxmacs-parse "no cap" 'dictation) '(:command "no cap")))
    (should (equal (voxmacs-parse "undo that" 'awake) '(:command "scratch that")))
    (should-not (voxmacs-parse "scratch that" 'awake))
    (should (equal (voxmacs-parse "window right" 'awake) '(:command "split right")))
    (should (equal (plist-get (voxmacs-parse "take this window two" 'awake) :window) 2))
    (should (equal (voxmacs-parse "say air remove" 'awake)
                   '(:command "dictate" :formatter "say" :text "air remove")))
    (let* ((awake (voxmacs-grammar-protocol-vocabulary 'awake))
           (template (lambda (id) (seq-find (lambda (tm) (equal (alist-get 'id tm) id)) (alist-get 'templates awake)))))
      (should (equal (alist-get 'rename (voxmacs-grammar-base-change))
                     '((sleep\ now . "nap time") (air . "alpha") (cap . "charlie"))))
      (should (equal (voxmacs-parse "nap time" 'awake) '(:command "sleep now")))
      (should-not (voxmacs-parse "sleep now" 'awake))
      (should (seq-contains-p (alist-get 'modifier (alist-get 'lists awake))
                              '((words . "beginning of") (value . "start of"))))
      (should (seq-contains-p (alist-get 'action (alist-get 'lists awake)) '((words . "remove") (value . "chuck"))))
      (should (equal (alist-get 'text (funcall template "{scratch that}")) "{undo that}")))))

(ert-deftest voxmacs-grammar-chain-words-are-as-said ()
  (let ((voxmacs-spoken-forms '(("air" . "alpha") ("chuck" . "remove") ("scratch that" . "undo that"))))
    (should (equal (mapcar #'car (voxmacs-parse-chain "remove alpha then undo that" 'awake))
                   '("remove alpha" "undo that")))))

(ert-deftest voxmacs-grammar-drop-phrase-drops-the-chain ()
  (dolist (text '("say hello cancel cancel" "chuck air cancel cancel" "say hello over chuck air cancel cancel"))
    (should (equal (voxmacs-parse-chain text 'awake) (list (list text :command "cancel cancel"))))))

(ert-deftest voxmacs-sayings-list-only-templates-that-name-the-command ()
  (should (member "<formatter> paste" (voxmacs-grammar-sayings "dictate")))
  (let ((voxmacs-spoken-forms '(("paste" . "yank"))))
    (should (member "<formatter> yank" (voxmacs-grammar-sayings "dictate")))
    (should (equal (voxmacs-parse "snake yank" 'awake) '(:command "dictate" :formatter "snake"))))
  (should-not (member "spell that [<formatter>] <letters>" (voxmacs-grammar-sayings "dictate")))
  (should-not (member "<reformat> <formatter> at <target>" (voxmacs-grammar-sayings "dictate")))
  (should (member "<pair> wrap <target>" (voxmacs-grammar-sayings "wrap")))
  (should-not (member "<pair> <wrap> <target>" (voxmacs-grammar-sayings "pair")))
  (should-not (member "pad <symbol>" (voxmacs-grammar-sayings "key"))))
