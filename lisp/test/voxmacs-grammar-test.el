;;; voxmacs-grammar-test.el --- Parser tests -*- lexical-binding: t -*-

(require 'ert)
(require 'voxmacs-grammar)

(defconst voxmacs-test--conformance
  (expand-file-name "../grammar/conformance.json" voxmacs-grammar--lisp-dir))

(defun voxmacs-test--expect->plist (expect)
  (cond
   ((null expect) nil)
   ((alist-get 'name expect) (list :command "run" :name (alist-get 'name expect)))
   ((alist-get 'command expect) (list :command (alist-get 'command expect)))
   ((alist-get 'mark expect)
    (list :action (alist-get 'action expect) :scope (alist-get 'scope expect)
          :mark (alist-get 'mark expect)))
   (t (list :action (alist-get 'action expect) :scope (alist-get 'scope expect)
            :color (alist-get 'color expect) :letter (alist-get 'letter expect)))))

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
  (should (equal (voxmacs-grammar-parse "take bravo" 'awake)
                 '(:action "take" :scope nil :color "default" :letter "bravo"))))

(ert-deftest voxmacs-grammar-rejects-partial-and-extra-words ()
  (dolist (s '("chuck blue" "chuck blue apple please" "please chuck blue apple" "chuck blue apple apple"))
    (should-not (voxmacs-grammar-parse s 'awake))))

(ert-deftest voxmacs-grammar-ambiguous-input-is-rejected ()
  (should-not (voxmacs-grammar-parse "chuck blue green apple" 'awake))
  (should-not (voxmacs-grammar-parse "chuck take apple" 'awake)))

(ert-deftest voxmacs-grammar-asleep-accepts-only-wake ()
  (should (equal (voxmacs-grammar-parse "voxmacs resume" 'asleep) '(:command "wake")))
  (should-not (voxmacs-grammar-parse "chuck apple" 'asleep))
  (should-not (voxmacs-grammar-parse "sleep now" 'asleep)))

(ert-deftest voxmacs-grammar-custom-wake-phrase ()
  (let ((voxmacs-wake-phrase "hey voxmacs"))
    (should (equal (voxmacs-grammar-parse "hey voxmacs" 'asleep) '(:command "wake")))
    (should-not (voxmacs-grammar-parse "voxmacs resume" 'asleep))))

(ert-deftest voxmacs-grammar-letter-chars ()
  (should (eq (voxmacs-grammar-letter-char "apple") ?a))
  (should (eq (voxmacs-grammar-letter-char "ram") ?r))
  (should (eq (voxmacs-grammar-letter-char "zero") ?z)))

(ert-deftest voxmacs-grammar-protocol-vocabulary-shape ()
  (let ((awake (json-parse-string (json-serialize (voxmacs-grammar-protocol-vocabulary 'awake))
                                  :object-type 'alist :array-type 'list))
        (asleep (json-parse-string (json-serialize (voxmacs-grammar-protocol-vocabulary 'asleep))
                                   :object-type 'alist :array-type 'list)))
    (should (member "<action> [<color>] <letter>" (alist-get 'templates awake)))
    (should (= 26 (length (alist-get 'letter (alist-get 'slots awake)))))
    (should (equal (alist-get 'templates asleep) '("voxmacs resume")))
    (should (null (alist-get 'slots asleep)))))
