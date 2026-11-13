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
                    (.mark (append (list :mark .mark) (when .number (list :number .number))))
                    (t (append (list :color .color :letter .letter) (when .shape (list :shape .shape)))))
              (when .window (list :window .window))
              (when .end (list :range .range :end (voxmacs-test--expect->target .end)))))))

(defun voxmacs-test--expect->plist (expect)
  (cond
   ((null expect) nil)
   ((member (alist-get 'command expect) '("mode" "next" "reformat"))
    (list :command (alist-get 'command expect) :name (alist-get 'name expect)))
   ((member (alist-get 'command expect) '("go" "select" "delete"))
    (let-alist expect (list :command .command :name .name :count .count :unit .unit)))
   ((member (alist-get 'command expect) '("spell" "format"))
    (append (list :command (alist-get 'command expect) :formatter (alist-get 'formatter expect))
            (when (equal (alist-get 'command expect) "spell") (list :text (alist-get 'text expect)))))
   ((equal (alist-get 'command expect) "split")
    (let-alist expect (list :command "split" :name .name :count .count)))
   ((equal (alist-get 'command expect) "tab") (list :command "tab" :name (alist-get 'name expect)))
   ((equal (alist-get 'command expect) "recent")
    (let-alist expect (list :command "recent" :name .name :count .count)))
   ((member (alist-get 'command expect) '("vocab" "replace" "prose"))
    (list :command (alist-get 'command expect) :text (alist-get 'text expect)))
   ((equal (alist-get 'command expect) "type") (list :command "type" :text (alist-get 'text expect)))
   ((equal (alist-get 'command expect) "key") (list :command "key" :keys (alist-get 'keys expect)))
   ((member (alist-get 'command expect) '("pair" "brief")) (list :command (alist-get 'command expect) :name (alist-get 'name expect)))
   ((equal (alist-get 'command expect) "macro")
    (append (list :command "macro" :name (alist-get 'name expect))
            (when-let* ((text (alist-get 'text expect))) (list :text text))))
   ((equal (alist-get 'command expect) "repeat") (list :command "repeat" :count (alist-get 'count expect 0)))
   ((alist-get 'name expect) (list :command "run" :name (alist-get 'name expect)))
   ((alist-get 'language expect) (list :command "force" :language (alist-get 'language expect)))
   ((alist-get 'text expect)
    (list :command "dictate" :formatter (alist-get 'formatter expect) :text (alist-get 'text expect)))
   ((alist-get 'command expect) (list :command (alist-get 'command expect)))
   (t (append (list :action (alist-get 'action expect))
              (voxmacs-test--expect->target expect)
              (when-let* ((dest (alist-get 'destination expect)))
                (list :position (alist-get 'position expect)
                      :destination (voxmacs-test--expect->target dest)))))))

(ert-deftest voxmacs-grammar-conformance ()
  (let* ((conf (json-parse-string
                (with-temp-buffer (insert-file-contents voxmacs-test--conformance) (buffer-string))
                :object-type 'alist :array-type 'list :null-object nil))
         (saved (copy-alist voxmacs-grammar--runtime-slots)))
    (unwind-protect
        (progn
          (pcase-dolist (`(,name . ,words) (alist-get 'runtime_slots conf))
            (voxmacs-grammar-set-runtime-slot (symbol-name name) words))
          (dolist (c (alist-get 'cases conf))
            (let-alist c
              (should (equal (list .vocabulary .input (voxmacs-grammar-parse .input (intern .vocabulary)))
                             (list .vocabulary .input (voxmacs-test--expect->plist .expect)))))))
      (setq voxmacs-grammar--runtime-slots saved)
      (voxmacs-grammar-set-runtime-slot "emacs" (cdr (assoc "emacs" saved))))))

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
    (should (member "<action> <target> [cancel cancel]" (alist-get 'templates awake)))
    (should (member "[<chain>] <mark>" (alist-get 'primitive (alist-get 'rules awake))))
    (should (alist-get 'position (alist-get 'slots awake)))
    (should (= 26 (length (alist-get 'letter (alist-get 'slots awake)))))
    (should (equal (alist-get 'templates asleep) '("wake up")))
    (should (null (alist-get 'slots asleep)))
    (should (null (alist-get 'rules asleep)))))
