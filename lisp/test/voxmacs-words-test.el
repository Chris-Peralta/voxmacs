;;; voxmacs-words-test.el --- The vocabulary and the code agree -*- lexical-binding: t -*-

(require 'ert)
(require 'voxmacs)

(defun voxmacs-test--slot (name)
  (copy-sequence (voxmacs-grammar--get 'slots (intern name))))

(defun voxmacs-test--meant (kind)
  "The names the vocabulary gives the actions, or with KIND `commands'
the commands, its {literals} among them, with \"wake\" for the wake
phrase and the drop phrase."
  (delete-dups
   (if (eq kind 'actions)
       (mapcan (lambda (slot) (voxmacs-test--slot slot)) (voxmacs-grammar--get 'meanings 'actions))
     (append (list "wake" (voxmacs-grammar--get 'drop))
             (mapcan (lambda (m)
                       (if (string-empty-p (cdr m)) (voxmacs-test--slot (symbol-name (car m))) (list (cdr m))))
                     (voxmacs-grammar--get 'meanings 'commands))
             (mapcan (lambda (v)
                       (mapcan (lambda (tm)
                                 (mapcan (lambda (tok) (and (string-prefix-p "{" tok) (list (substring tok 1 -1))))
                                         (voxmacs-grammar--tokenize tm)))
                               (cdr v)))
                     (voxmacs-grammar--get 'templates))))))

(defun voxmacs-test--defined (registry)
  "Names in REGISTRY, but those of tables whose words are runtime slots':
a user's, and those heard only in a mode."
  (seq-difference (mapcar #'car registry)
                  (mapcan (lambda (table) (copy-sequence (alist-get (car table) voxmacs--tables)))
                          (append voxmacs--command-conditions voxmacs--action-conditions))))

(ert-deftest voxmacs-every-action-and-command-word-has-a-definition ()
  (should (equal (sort (voxmacs-test--meant 'actions) #'string<)
                 (sort (voxmacs-test--defined voxmacs--actions) #'string<)))
  (should (equal (sort (voxmacs-test--meant 'commands) #'string<)
                 (sort (voxmacs-test--defined voxmacs--commands) #'string<))))

(ert-deftest voxmacs-every-scope-word-has-a-definition ()
  (dolist (scope (append (voxmacs-test--slot "scope") (voxmacs-test--slot "codescope") '("glyph")))
    (should (voxmacs-scopes-defined-p scope))))

(ert-deftest voxmacs-every-mark-word-has-a-definition ()
  (should (equal (sort (append (voxmacs-test--slot "mark") (voxmacs-test--slot "register")) #'string<)
                 (sort (mapcar #'car voxmacs--marks) #'string<))))

(ert-deftest voxmacs-lisp-tables-match-the-vocabularys-snapshot ()
  (pcase-dolist (`(,slot . ,words) voxmacs--table-slots)
    (should (equal (cons slot (sort (funcall words) #'string<))
                   (cons slot (sort (voxmacs-test--slot slot) #'string<)))))
  (should (equal (sort (mapcar #'car voxmacs--abbreviations) #'string<)
                 (sort (voxmacs-test--slot "abbreviation") #'string<))))

(ert-deftest voxmacs-word-lists-in-lisp-match-the-vocabulary ()
  (should-not (seq-difference voxmacs-dictate--prose (voxmacs-test--slot "formatter")))
  (should-not (seq-difference (mapcar #'car voxmacs-hats--spoken-shapes) (voxmacs-test--slot "shape")))
  (should (equal (sort (mapcar #'car voxmacs--command-rows) #'string<)
                 (sort (append (voxmacs-test--slot "rowcommand") (voxmacs-test--slot "countcommand")) #'string<)))
  (should (equal (mapcar #'car voxmacs--lookup-rows) (voxmacs-test--slot "lookup"))))

(provide 'voxmacs-words-test)
