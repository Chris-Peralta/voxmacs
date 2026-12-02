;;; voxmacs-windows-test.el --- Hat shapes, window marks, splits and tabs -*- lexical-binding: t -*-

(require 'voxmacs-test-helpers)

(ert-deftest voxmacs-shaped-hats-are-separate-hats ()
  (voxmacs-test-with-buffer "alpha apple" '(("blue" ?a 1) ("blue fox" ?a 7))
    (voxmacs-test-from-timer "chuck blue fox air")
    (should (equal (buffer-string) "alpha"))
    (voxmacs-test-from-timer "chuck blue air")
    (should (equal (buffer-string) ""))))

(ert-deftest voxmacs-hat-styles-limit-what-the-grammar-names ()
  (cl-letf (((symbol-function 'voxmacs--stop) #'ignore))
    (let ((voxmacs-hat-shapes '(fox eye))
          (voxmacs-hat-colors '(blue red))
          (voxmacs-hat-extra-colors '(navy user-color-three))
          (shapes hatty-shapes))
      (voxmacs-mode 1)
      (unwind-protect
          (progn
            (should (assq 'fox hatty-shapes))
            (should-not (assq 'bolt hatty-shapes))
            (should (assq 'navy hatty-colors))
            (should-not (assq 'green hatty-colors))
            (should (voxmacs-grammar-parse "chuck red air" 'awake))
            (should-not (voxmacs-grammar-parse "chuck green air" 'awake))
            (should (voxmacs-grammar-parse "chuck navy fox air" 'awake))
            (should (voxmacs-grammar-parse "chuck user color three air" 'awake))
            (should-not (voxmacs-grammar-parse "chuck user color four air" 'awake))
            (should (voxmacs-grammar-parse "chuck glim air" 'awake))
            (should-not (voxmacs-grammar-parse "chuck bolt air" 'awake))
            (should-not (voxmacs-grammar-parse "chuck apricot air" 'awake)))
        (voxmacs-mode -1))
      (should (eq hatty-shapes shapes)))))

(defmacro voxmacs-test-with-split (left right &rest body)
  "Run BODY in a frame split side by side: window one shows LEFT, with
point at its end, window two RIGHT with \"beta\" selected, if present."
  (declare (indent 2))
  `(voxmacs-test-with-buffer ,left nil
     (transient-mark-mode 1)
     (delete-other-windows)
     (let ((other (generate-new-buffer "*voxmacs-other*")))
       (unwind-protect
           (progn
             (with-selected-window (split-window-right)
               (switch-to-buffer other)
               (insert ,right)
               (goto-char (point-min))
               (when (search-forward "beta" nil t)
                 (set-mark (match-beginning 0))))
             ,@body)
         (kill-buffer other)))))

(ert-deftest voxmacs-window-mark-names-another-windows-selection ()
  (voxmacs-test-with-split "one " "alpha beta gamma"
    (voxmacs-test-from-timer "bring this split two")
    (should (equal (buffer-string) "one beta"))
    (voxmacs-test-from-timer "bring split two")
    (should (equal (buffer-string) "one betabeta"))))

(ert-deftest voxmacs-window-mark-takes-modifiers ()
  (voxmacs-test-with-split "one" "alpha beta\ngamma"
    (voxmacs-test-from-timer "chuck line split two")
    (should (equal (with-current-buffer "*voxmacs-other*" (buffer-string)) "gamma"))
    (should (equal (buffer-string) "one"))
    (voxmacs-test-from-timer "chuck split three")
    (should (equal (buffer-string) "one"))))

(ert-deftest voxmacs-split-commands-manage-windows ()
  (voxmacs-test-with-buffer "text" nil
    (delete-other-windows)
    (let ((first (selected-window)))
      (voxmacs-test-from-timer "split right")
      (should (= (count-windows) 2))
      (should-not (eq (selected-window) first))
      (voxmacs-test-from-timer "go split one")
      (should (eq (selected-window) first))
      (voxmacs-test-from-timer "split next")
      (should-not (eq (selected-window) first))
      (voxmacs-test-from-timer "split down")
      (should (= (count-windows) 3))
      (voxmacs-test-from-timer "split solo")
      (should (= (count-windows) 1))
      (voxmacs-test-from-timer "go split four")
      (should (= (count-windows) 1)))))

(ert-deftest voxmacs-split-grow-and-shrink-resize ()
  (voxmacs-test-with-buffer "text" nil
    (delete-other-windows)
    (split-window-below)
    (let ((height (window-height)))
      (voxmacs-test-from-timer "split grow two")
      (should (= (window-height) (+ height 2)))
      (voxmacs-test-from-timer "split shrink")
      (should (= (window-height) (- (+ height 2) voxmacs-split-resize-lines))))))

(ert-deftest voxmacs-tab-commands-manage-tabs ()
  (voxmacs-test-with-buffer "text" nil
    (let ((tabs (length (funcall tab-bar-tabs-function))))
      (voxmacs-test-from-timer "tab open")
      (should (= (length (funcall tab-bar-tabs-function)) (1+ tabs)))
      (voxmacs-test-from-timer "tab close")
      (should (= (length (funcall tab-bar-tabs-function)) tabs)))))

(ert-deftest voxmacs-split-clear-and-flip ()
  (voxmacs-test-with-split "one" "two"
    (let ((first (selected-window)))
      (voxmacs-test-from-timer "split flip")
      (should (equal (buffer-name (window-buffer first)) "*voxmacs-other*"))
      (voxmacs-test-from-timer "split clear")
      (should (= (count-windows) 1)))))

(ert-deftest voxmacs-split-widen-and-narrow-resize-columns ()
  (voxmacs-test-with-split "one" "two"
    (let ((width (window-width)))
      (voxmacs-test-from-timer "split widen two")
      (should (= (window-width) (+ width 2)))
      (voxmacs-test-from-timer "split narrow")
      (should (= (window-width) (- (+ width 2) voxmacs-split-resize-lines))))))

(ert-deftest voxmacs-go-tab-selects-by-number ()
  (voxmacs-test-with-buffer "text" nil
    (let ((tabs (length (funcall tab-bar-tabs-function))))
      (unwind-protect
          (progn
            (voxmacs-test-from-timer "tab open")
            (voxmacs-test-from-timer "tab duplicate")
            (should (= (length (funcall tab-bar-tabs-function)) (+ tabs 2)))
            (voxmacs-test-from-timer "go tab one")
            (should (= (tab-bar--current-tab-index) 0))
            (voxmacs-test-from-timer "go tab final")
            (should (= (tab-bar--current-tab-index) (1+ tabs)))
            (let (messages)
              (cl-letf (((symbol-function 'message)
                         (lambda (fmt &rest args) (when fmt (push (apply #'format fmt args) messages)))))
                (voxmacs-test-from-timer "go tab nine" "go tab zero"))
              (should (member "voxmacs: No tab 9" messages))
              (should (member "voxmacs: No tab 0" messages))
              (should (= (tab-bar--current-tab-index) (1+ tabs))))
            (voxmacs-test-from-timer "tab close")
            (voxmacs-test-from-timer "tab restore")
            (should (= (length (funcall tab-bar-tabs-function)) (+ tabs 2))))
        (while (> (length (funcall tab-bar-tabs-function)) tabs) (tab-bar-close-tab))))))

(ert-deftest voxmacs-user-colors-name-their-hats ()
  (voxmacs-test-with-buffer "alpha apple" '(("user color three" ?a 1) ("navy" ?a 7))
    (voxmacs-test-from-timer "chuck user color three air")
    (should (equal (buffer-string) "apple"))))

(provide 'voxmacs-windows-test)
