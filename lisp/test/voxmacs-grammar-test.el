;;; voxmacs-grammar-test.el --- Parser tests -*- lexical-binding: t -*-

(require 'ert)
(require 'voxmacs-grammar)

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
                (should (equal (list .vocabulary .input (voxmacs-grammar-parse .input (intern .vocabulary)))
                               (list .vocabulary .input
                                     (append (voxmacs-test--expect->plist .expect)
                                             (when .then (list :then (mapcar #'voxmacs-test--expect->plist .then)))))))
                (when .slots
                  (setq voxmacs-grammar--runtime-slots shared)
                  (voxmacs-grammar-set-runtime-slot "emacs" (cdr (assoc "emacs" shared))))))))
      (setq voxmacs-grammar--runtime-slots saved)
      (voxmacs-grammar-set-runtime-slot "emacs" (cdr (assoc "emacs" saved))))))

(defmacro voxmacs-test-with-vocabulary-edit (edit &rest body)
  "Run BODY with the vocabulary file changed by EDIT, a function of its
text."
  (declare (indent 1))
  `(let ((file (make-temp-file "voxmacs-vocabulary" nil ".json")))
     (unwind-protect
         (progn
           (with-temp-file file
             (insert (funcall ,edit (with-temp-buffer
                                      (insert-file-contents voxmacs-vocabulary-file)
                                      (buffer-string)))))
           (let ((voxmacs-vocabulary-file file))
             ,@body))
       (delete-file file))))

(ert-deftest voxmacs-grammar-refuses-a-vocabulary-without-roles ()
  (voxmacs-test-with-vocabulary-edit
      (lambda (text) (replace-regexp-in-string "\"roles\"" "\"unread\"" text))
    (should-error (voxmacs-grammar-parse "take blue bomb" 'awake))))

(ert-deftest voxmacs-grammar-default-color ()
  (should (equal (voxmacs-grammar-parse "take bomb" 'awake)
                 '(:action "take" :modifiers nil :color "default" :letter "bomb"))))

(ert-deftest voxmacs-grammar-rejects-partial-and-extra-words ()
  (dolist (s '("chuck blue" "chuck blue air please" "please chuck blue air" "chuck blue air air"))
    (should-not (voxmacs-grammar-parse s 'awake))))

(ert-deftest voxmacs-grammar-ambiguous-input-is-rejected ()
  (should-not (voxmacs-grammar-parse "chuck blue green air" 'awake))
  (should-not (voxmacs-grammar-parse "chuck take air" 'awake)))

(ert-deftest voxmacs-grammar-asleep-accepts-only-wake ()
  (should (equal (voxmacs-grammar-parse "wake up" 'asleep) '(:command "wake")))
  (should-not (voxmacs-grammar-parse "chuck air" 'asleep))
  (should-not (voxmacs-grammar-parse "sleep now" 'asleep)))

(ert-deftest voxmacs-grammar-custom-wake-phrase ()
  (let ((voxmacs-wake-phrase "hey voxmacs"))
    (should (equal (voxmacs-grammar-parse "hey voxmacs" 'asleep) '(:command "wake")))
    (should-not (voxmacs-grammar-parse "wake up" 'asleep))))

(ert-deftest voxmacs-grammar-letter-chars ()
  (should (eq (voxmacs-grammar-letter-char "air") ?a))
  (should (eq (voxmacs-grammar-letter-char "ram") ?r))
  (should (eq (voxmacs-grammar-letter-char "zone") ?z)))

(ert-deftest voxmacs-grammar-protocol-vocabulary-shape ()
  (let ((awake (json-parse-string (json-serialize (voxmacs-grammar-protocol-vocabulary 'awake))
                                  :object-type 'alist :array-type 'list))
        (asleep (json-parse-string (json-serialize (voxmacs-grammar-protocol-vocabulary 'asleep))
                                   :object-type 'alist :array-type 'list)))
    (should (member "<action> <target>" (alist-get 'templates awake)))
    (should (equal (alist-get 'separator (alist-get 'chain awake)) "then"))
    (should (equal (alist-get 'drop (alist-get 'chain awake)) "cancel cancel"))
    (should (member "{sleep now}" (alist-get 'ends (alist-get 'chain awake))))
    (should (member "[<chain>] <mark>" (alist-get 'primitive (alist-get 'rules awake))))
    (should (alist-get 'position (alist-get 'slots awake)))
    (should (= 26 (length (alist-get 'letter (alist-get 'slots awake)))))
    (should (member "thirty" (alist-get 'numbers awake)))
    (should (equal (alist-get 'templates asleep) '("wake up")))
    (should (null (alist-get 'slots asleep)))
    (should (null (alist-get 'numbers asleep)))
    (should (null (alist-get 'rules asleep)))
    (should (null (alist-get 'chain asleep)))))

(ert-deftest voxmacs-grammar-spoken-forms-rename-entries ()
  (let* ((chuck-air (voxmacs-grammar-parse "chuck air" 'awake))
         (voxmacs-spoken-forms '(("air" . "alpha") ("chuck" . "remove") ("cap" . "charlie")
                                 ("start of" . "beginning of") ("scratch that" . "undo that")
                                 ("split" . "window") ("sleep now" . "nap time"))))
    (should (equal (voxmacs-grammar-parse "remove alpha" 'awake) chuck-air))
    (should-not (voxmacs-grammar-parse "chuck alpha" 'awake))
    (should-not (voxmacs-grammar-parse "remove air" 'awake))
    (should (equal (plist-get (voxmacs-grammar-parse "take beginning of charlie" 'awake) :modifiers)
                   '((:type "start of"))))
    (should (equal (voxmacs-grammar-parse "no cap" 'dictation) '(:command "no cap")))
    (should (equal (voxmacs-grammar-parse "undo that" 'awake) '(:command "scratch that")))
    (should-not (voxmacs-grammar-parse "scratch that" 'awake))
    (should (equal (voxmacs-grammar-parse "window right" 'awake) '(:command "split right")))
    (should (equal (plist-get (voxmacs-grammar-parse "take this window two" 'awake) :window) 2))
    (should (equal (voxmacs-grammar-parse "say air remove" 'awake)
                   '(:command "dictate" :formatter "say" :text "air remove")))
    (let ((awake (voxmacs-grammar-protocol-vocabulary 'awake)))
      (should (seq-contains-p (alist-get 'letter (alist-get 'slots awake)) "alpha"))
      (should-not (seq-contains-p (alist-get 'letter (alist-get 'slots awake)) "air"))
      (should (seq-contains-p (alist-get 'modifier (alist-get 'slots awake)) "beginning of"))
      (should (seq-contains-p (alist-get 'templates awake) "<action> <target>"))
      (should (seq-contains-p (alist-get 'templates awake) "{undo that}"))
      (should (seq-contains-p (alist-get 'ends (alist-get 'chain awake)) "{nap time}")))))

(ert-deftest voxmacs-grammar-chain-words-are-as-said ()
  (let ((voxmacs-spoken-forms '(("air" . "alpha") ("chuck" . "remove") ("scratch that" . "undo that"))))
    (should (equal (mapcar #'car (voxmacs-grammar-parse-chain "remove alpha then undo that" 'awake))
                   '("remove alpha" "undo that")))))

(ert-deftest voxmacs-grammar-drop-phrase-drops-the-chain ()
  (dolist (text '("say hello cancel cancel" "chuck air cancel cancel" "say hello over chuck air cancel cancel"))
    (should (equal (voxmacs-grammar-parse-chain text 'awake) (list (list text :command "cancel cancel"))))))

(ert-deftest voxmacs-sayings-list-only-templates-that-name-the-command ()
  (should (member "<formatter> paste" (voxmacs-grammar-sayings "dictate")))
  (let ((voxmacs-spoken-forms '(("paste" . "yank"))))
    (should (member "<formatter> yank" (voxmacs-grammar-sayings "dictate")))
    (should (equal (voxmacs-grammar-parse "snake yank" 'awake) '(:command "dictate" :formatter "snake"))))
  (should-not (member "spell that [<formatter>] <letters>" (voxmacs-grammar-sayings "dictate")))
  (should-not (member "<reformat> <formatter> at <target>" (voxmacs-grammar-sayings "dictate")))
  (should (member "<pair> wrap <target>" (voxmacs-grammar-sayings "wrap")))
  (should-not (member "<pair> <wrap> <target>" (voxmacs-grammar-sayings "pair")))
  (should-not (member "pad <symbol>" (voxmacs-grammar-sayings "key"))))
