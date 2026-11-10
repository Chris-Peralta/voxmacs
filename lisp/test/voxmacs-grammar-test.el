;;; voxmacs-grammar-test.el --- Parser tests -*- lexical-binding: t -*-

(require 'ert)
(require 'voxmacs-grammar)

(defconst voxmacs-test--conformance
  (expand-file-name "../grammar/conformance.json" voxmacs-grammar--lisp-dir))

(defun voxmacs-test--expect->target (expect)
  (cond
   ((alist-get 'items expect)
    (list :items (mapcar #'voxmacs-test--expect->target (alist-get 'items expect))))
   ((alist-get 'every expect)
    (cons :every (cons (alist-get 'every expect)
                       (voxmacs-test--expect->target (assq-delete-all 'every (copy-alist expect))))))
   (t
    (append (list :scope (alist-get 'scope expect))
            (if (alist-get 'mark expect)
                (list :mark (alist-get 'mark expect))
              (list :color (alist-get 'color expect) :letter (alist-get 'letter expect)))
            (when-let* ((m (alist-get 'modifier expect))) (list :modifier m))
            (when-let* ((end (alist-get 'end expect))) (list :end (voxmacs-test--expect->target end)))))))

(defun voxmacs-test--expect->plist (expect)
  (cond
   ((null expect) nil)
   ((alist-get 'name expect) (list :command "run" :name (alist-get 'name expect)))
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
                 '(:action "take" :scope nil :color "default" :letter "bomb"))))

(ert-deftest voxmacs-grammar-rejects-partial-and-extra-words ()
  (dolist (s '("chuck blue" "chuck blue air please" "please chuck blue air" "chuck blue air air"))
    (should-not (voxmacs-grammar-parse s 'awake))))

(ert-deftest voxmacs-grammar-ambiguous-input-is-rejected ()
  (should-not (voxmacs-grammar-parse "chuck blue green air" 'awake))
  (should-not (voxmacs-grammar-parse "chuck take air" 'awake)))

(ert-deftest voxmacs-grammar-asleep-accepts-only-wake ()
  (should (equal (voxmacs-grammar-parse "voxmacs resume" 'asleep) '(:command "wake")))
  (should-not (voxmacs-grammar-parse "chuck air" 'asleep))
  (should-not (voxmacs-grammar-parse "sleep now" 'asleep)))

(ert-deftest voxmacs-grammar-custom-wake-phrase ()
  (let ((voxmacs-wake-phrase "hey voxmacs"))
    (should (equal (voxmacs-grammar-parse "hey voxmacs" 'asleep) '(:command "wake")))
    (should-not (voxmacs-grammar-parse "voxmacs resume" 'asleep))))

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
    (should (member "[<modifier>] <mark>" (alist-get 'primitive (alist-get 'rules awake))))
    (should (alist-get 'position (alist-get 'slots awake)))
    (should (= 26 (length (alist-get 'letter (alist-get 'slots awake)))))
    (should (equal (alist-get 'templates asleep) '("voxmacs resume")))
    (should (null (alist-get 'slots asleep)))
    (should (null (alist-get 'rules asleep)))))
