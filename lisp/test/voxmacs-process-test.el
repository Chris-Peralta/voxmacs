;;; voxmacs-process-test.el --- Bridge tests against a fake helper -*- lexical-binding: t -*-

(require 'voxmacs-test-helpers)

(defconst voxmacs-test--fake
  (expand-file-name "fake-voiced.py" (file-name-directory (or load-file-name buffer-file-name))))

(defconst voxmacs-test--hello '((emit . ((type . "hello") (protocol . 1) (recognizer . "fake") (mode . "fake")))))
(defconst voxmacs-test--ready '((emit . ((type . "ready")))))

(defun voxmacs-test--phrase (text &optional seq)
  `((emit . ((type . "phrase") (text . ,text) (seq . ,(or seq "current"))))))

(defmacro voxmacs-test-with-helper (scenario &rest body)
  "Run BODY with the fake helper replaying SCENARIO in a pinned test buffer.
Inside BODY, `received' returns the messages the helper got."
  (declare (indent 1))
  `(let* ((file (make-temp-file "voxmacs-scenario" nil ".json"
                                (json-serialize (vconcat ,scenario))))
          (voxmacs-helper-program voxmacs-test--fake)
          (voxmacs-helper-args (list file))
          (voxmacs--seq 0)
          (received (lambda ()
                      (with-temp-buffer
                        (when (file-exists-p (concat file ".received"))
                          (insert-file-contents (concat file ".received")))
                        (mapcar (lambda (l) (json-parse-string l :object-type 'alist))
                                (split-string (buffer-string) "\n" t))))))
     (unwind-protect
         (voxmacs-test-with-buffer "alpha beta gamma\n" '(("default" ?a 1) ("blue" ?b 7) ("default" ?g 12))
           (add-hook 'voxmacs-state-change-functions #'voxmacs--on-state-change)
           (add-hook 'post-command-hook #'voxmacs--after-command)
           (voxmacs--start)
           ,@body)
       (remove-hook 'voxmacs-state-change-functions #'voxmacs--on-state-change)
       (remove-hook 'post-command-hook #'voxmacs--after-command)
       (when voxmacs--process (delete-process voxmacs--process))
       (setq voxmacs--process nil)
       (delete-file file)
       (ignore-errors (delete-file (concat file ".received"))))))

(defun voxmacs-test--wait (pred &optional seconds)
  (with-timeout ((or seconds 5) (error "Timed out waiting"))
    (while (not (funcall pred))
      (accept-process-output nil 0.02)
      (when unread-command-events (voxmacs-test--command-loop)))))

(define-minor-mode voxmacs-test-warm-mode "For tests.")

(defun voxmacs-test--settle () (dotimes (_ 10) (accept-process-output nil 0.02)))

(ert-deftest voxmacs-bridge-starts-awake-and-executes-phrases ()
  (voxmacs-test-with-helper (list voxmacs-test--hello voxmacs-test--ready '((wait_vocab . 1))
                                  (voxmacs-test--phrase "chuck blue bomb"))
    (voxmacs-test--wait (lambda () (equal (buffer-string) "alpha gamma\n")))
    (should (eq (voxmacs-status) 'awake))
    (let ((vocab (car (funcall received))))
      (should (equal (alist-get 'type vocab) "set_vocabulary"))
      (should (equal (alist-get 'name vocab) "awake")))))

(ert-deftest voxmacs-bridge-listens-for-emacs-command-names ()
  (voxmacs-test-with-helper (list voxmacs-test--hello voxmacs-test--ready '((wait_vocab . 1)))
    (voxmacs-test--wait (lambda () (eq (voxmacs-status) 'awake)))
    (let* ((grammar (alist-get 'grammar (car (funcall received))))
           (names (alist-get 'emacs (alist-get 'lists grammar))))
      (should (seq-some (lambda (tm) (equal (alist-get 'text tm) "{run} <emacs>")) (alist-get 'templates grammar)))
      (should (seq-contains-p names "save buffer"))
      (should-not (seq-contains-p names "voxmacs test internal")))))

(ert-deftest voxmacs-bridge-builds-ahead-the-words-of-a-mode-that-is-off ()
  (voxmacs-test-with-helper (list voxmacs-test--hello voxmacs-test--ready '((wait_vocab . 1)))
    (voxmacs-test--wait (lambda () voxmacs--listening))
    (unwind-protect
        (progn
          (voxmacs-define-commands 'voxmacs-test '(("shout here" ignore)) :when 'voxmacs-test-warm-mode)
          (voxmacs--warm)
          (voxmacs-test--wait
           (lambda ()
             (seq-some (lambda (m)
                         (and (equal (alist-get 'type m) "warm_vocabulary")
                              (seq-contains-p (alist-get 'customcommand (alist-get 'lists (alist-get 'grammar m)))
                                              "shout here")))
                       (funcall received))))
          (should-not (member "shout here" (cdr (assoc "customcommand" voxmacs-grammar--runtime-slots)))))
      (voxmacs-define-commands 'voxmacs-test nil))))

(defvar voxmacs-test-warm-mode-map (make-sparse-keymap))
(defun voxmacs-test-warm-hello () (interactive))
(defun voxmacs-test-warm-later () (interactive))

(ert-deftest voxmacs-bridge-builds-ahead-a-family-but-reads-its-keymap-when-its-mode-is-on ()
  (voxmacs-test-with-helper (list voxmacs-test--hello voxmacs-test--ready '((wait_vocab . 1)))
    (voxmacs-test--wait (lambda () voxmacs--listening))
    (define-key voxmacs-test-warm-mode-map "a" #'voxmacs-test-warm-hello)
    (unwind-protect
        (progn
          (voxmacs-define-family "warming" 'voxmacs-test-warm-mode "voxmacs-test-warm-")
          (let ((voxmacs-warm-count 100)) (voxmacs--warm))
          (voxmacs-test--wait
           (lambda ()
             (seq-some (lambda (m)
                         (seq-contains-p (alist-get 'customcommand (alist-get 'lists (alist-get 'grammar m)))
                                         "warming hello"))
                       (funcall received))))
          (define-key voxmacs-test-warm-mode-map "b" #'voxmacs-test-warm-later)
          (with-temp-buffer
            (set-window-buffer nil (current-buffer))
            (voxmacs-test-warm-mode 1)
            (voxmacs--update-slots)
            (should (voxmacs-grammar-parse "warming later" 'awake))))
      (setq voxmacs-test-warm-mode-map (make-sparse-keymap))
      (voxmacs-define-family "warming" 'voxmacs-test-warm-mode "voxmacs-test-warm-")
      (setq voxmacs--families (assq-delete-all 'voxmacs-test-warm-mode voxmacs--families)))))

(ert-deftest voxmacs-bridge-refuses-other-protocol-versions ()
  (voxmacs-test-with-helper '(((emit . ((type . "hello") (protocol . 2)))) ((emit . ((type . "ready")))))
    (voxmacs-test--wait (lambda () (not (voxmacs-running-p))))
    (should (eq (voxmacs-status) 'off))
    (should-not (seq-find (lambda (m) (equal (alist-get 'type m) "set_vocabulary")) (funcall received)))))

(ert-deftest voxmacs-bridge-drops-stale-results-even-with-reused-names ()
  ;; awake (seq 1), drowse -> asleep (seq 2), wake -> awake (seq 3).
  ;; A phrase stamped with seq 1 is stale even though seq 3 is also "awake".
  (voxmacs-test-with-helper (list voxmacs-test--hello voxmacs-test--ready '((wait_vocab . 1))
                                  (voxmacs-test--phrase "sleep now") '((wait_vocab . 2))
                                  (voxmacs-test--phrase "wake up") '((wait_vocab . 3))
                                  (voxmacs-test--phrase "chuck blue bomb" 1)
                                  (voxmacs-test--phrase "chuck air" 2)
                                  '((emit . ((type . "partial") (text . "chuck gust") (seq . "current"))))
                                  '((emit . ((type . "rejected") (text . "chuck gust please") (seq . "current"))))
                                  '((emit . ((type . "marker")))))
    (voxmacs-test--wait (lambda () (= 3 (length (funcall received)))))
    (voxmacs-test--settle)
    (should (eq voxmacs-state 'awake))
    (should (equal (mapcar (lambda (m) (alist-get 'name m)) (funcall received)) '("awake" "asleep" "awake")))
    (should (equal (buffer-string) "alpha beta gamma\n"))))

(ert-deftest voxmacs-bridge-ignores-commands-while-asleep ()
  (voxmacs-test-with-helper (list voxmacs-test--hello voxmacs-test--ready '((wait_vocab . 1))
                                  (voxmacs-test--phrase "sleep now") '((wait_vocab . 2))
                                  (voxmacs-test--phrase "chuck blue bomb"))
    (voxmacs-test--wait (lambda () (= 2 (length (funcall received)))))
    (voxmacs-test--settle)
    (should (eq (voxmacs-status) 'asleep))
    (should (equal (buffer-string) "alpha beta gamma\n"))))

(ert-deftest voxmacs-bridge-surfaces-helper-errors ()
  (voxmacs-test-with-helper (list voxmacs-test--hello
                                  '((emit . ((type . "error") (code . "mic_unavailable") (message . "no device")))))
    (let ((messages nil))
      (cl-letf (((symbol-function 'message)
                 (lambda (fmt &rest args) (push (apply #'format fmt args) messages))))
        (voxmacs-test--wait (lambda () (seq-find (lambda (m) (string-match-p "mic_unavailable" m)) messages)))))))

(defun voxmacs-test--level (&rest problems)
  "A startup report, or with a first argument of `check' a requested one."
  `((emit . ((type . "audio_level")
             ,@(when (eq (car problems) 'check) (pop problems) '((seq . "check")))
             (level . ((peak_db . -3.0) (speech_db . -20.5) (noise_db . -61.0) (clipped . 0.0)
                       (problems . ,(vconcat problems))))))))

(defmacro voxmacs-test-messages (&rest body)
  "Run BODY, then return the messages it showed, oldest first."
  `(let ((messages nil))
     (cl-letf (((symbol-function 'message)
                (lambda (fmt &rest args) (when fmt (push (apply #'format fmt args) messages)))))
       ,@body)
     (nreverse messages)))

(ert-deftest voxmacs-bridge-warns-of-a-poor-microphone-at-startup ()
  (voxmacs-test-with-helper (list voxmacs-test--hello voxmacs-test--ready '((wait_vocab . 1))
                                  (voxmacs-test--level "clipping" "no_speech"))
    (should (member "voxmacs: microphone: it clips: lower the input volume (M-x voxmacs-check-microphone measures again)"
                    (voxmacs-test-messages
                     (voxmacs-test--wait (lambda () (seq-find (lambda (m) (string-search "clips" m)) messages))))))))

(ert-deftest voxmacs-bridge-says-nothing-of-a-silent-start ()
  (voxmacs-test-with-helper (list voxmacs-test--hello voxmacs-test--ready '((wait_vocab . 1))
                                  (voxmacs-test--level "no_speech") '((stderr . "done")))
    (should-not (seq-find (lambda (m) (string-search "microphone" m))
                          (voxmacs-test-messages
                           (voxmacs-test--wait (lambda ()
                                                 (with-current-buffer "*voxmacs-log*"
                                                   (string-search "stderr done" (buffer-string))))))))))

(ert-deftest voxmacs-check-microphone-reports-what-the-helper-measured ()
  (voxmacs-test-with-helper (list voxmacs-test--hello voxmacs-test--ready '((wait_vocab . 1))
                                  ;; The startup report crosses the request.
                                  '((wait_for . "check_audio")) (voxmacs-test--level "no_speech")
                                  (voxmacs-test--level 'check))
    (voxmacs-test--wait (lambda () (eq (voxmacs-status) 'awake)))
    (should (member "voxmacs: microphone speech -20.5 dBFS, noise -61.0 dBFS: fine"
                    (voxmacs-test-messages
                     (voxmacs-check-microphone)
                     (voxmacs-test--wait (lambda () (seq-find (lambda (m) (string-search "fine" m)) messages))))))))

(ert-deftest voxmacs-check-microphone-gives-up-without-a-report ()
  (voxmacs-test-with-helper (list voxmacs-test--hello voxmacs-test--ready '((wait_vocab . 1)))
    (voxmacs-test--wait (lambda () (eq (voxmacs-status) 'awake)))
    (let ((voxmacs--level-timeout 0.2))
      (voxmacs-test-messages
       (voxmacs-check-microphone)
       (voxmacs-test--wait (lambda () (seq-find (lambda (m) (string-search "too little audio" m)) messages)))))))

(ert-deftest voxmacs-normalize-microphone-reaches-the-helper-and-restarts-it ()
  (let ((voxmacs-normalize-microphone t))
    (voxmacs-test-with-helper (list voxmacs-test--hello voxmacs-test--ready '((wait_vocab . 1)))
      (voxmacs-test--wait (lambda () (eq (voxmacs-status) 'awake)))
      (voxmacs-sleep)
      (let ((first voxmacs--process))
        (should-not (member "-front-end" (process-command first)))
        (setopt voxmacs-normalize-microphone nil)
        (should-not (process-live-p first))
        (should (equal (cadr (member "-front-end" (process-command voxmacs--process))) "none"))
        (should (eq voxmacs-state 'asleep))))))

(ert-deftest voxmacs-bridge-reports-crashes ()
  (voxmacs-test-with-helper (list voxmacs-test--hello voxmacs-test--ready '((wait_vocab . 1)) '((exit . 3)))
    (let ((messages nil))
      (cl-letf (((symbol-function 'message)
                 (lambda (fmt &rest args) (push (apply #'format fmt args) messages))))
        (voxmacs-test--wait (lambda () (not (voxmacs-running-p))))
        (voxmacs-test--settle))
      (should (eq (voxmacs-status) 'off))
      (should (seq-find (lambda (m) (string-match-p "exited unexpectedly" m)) messages)))))

;;;; macOS microphone permission

(defmacro voxmacs-test-with-macos-app (plist &rest body)
  "Run BODY as GUI Emacs on macOS from an Emacs.app whose Info.plist is PLIST."
  (declare (indent 1))
  `(let* ((app (make-temp-file "voxmacs-app" t))
          (macos (expand-file-name "Emacs.app/Contents/MacOS/" app))
          (system-type 'darwin)
          (initial-window-system 'ns)
          (invocation-directory macos))
     (unwind-protect
         (progn
           (make-directory macos t)
           (with-temp-file (expand-file-name "../Info.plist" macos) (insert ,plist))
           ,@body)
       (delete-directory app t))))

(defconst voxmacs-test--plist-without-mic
  "<plist><dict><key>CFBundleIdentifier</key><string>org.gnu.Emacs</string></dict></plist>")

(defconst voxmacs-test--plist-with-mic
  "<plist><dict><key>NSMicrophoneUsageDescription</key><string>Voice editing</string></dict></plist>")

(ert-deftest voxmacs-macos-refuses-an-app-without-the-microphone-key ()
  (voxmacs-test-with-macos-app voxmacs-test--plist-without-mic
    (let ((err (should-error (voxmacs-test-with-helper (list voxmacs-test--hello voxmacs-test--ready) nil)
                             :type 'user-error)))
      (should (string-match-p "NSMicrophoneUsageDescription" (cadr err))))
    (should (eq (voxmacs-status) 'off))))

(ert-deftest voxmacs-macos-starts-an-app-with-the-microphone-key ()
  (voxmacs-test-with-macos-app voxmacs-test--plist-with-mic
    (voxmacs-test-with-helper (list voxmacs-test--hello voxmacs-test--ready)
      (voxmacs-test--wait (lambda () (eq (voxmacs-status) 'awake))))))

(ert-deftest voxmacs-macos-check-can-be-turned-off ()
  (voxmacs-test-with-macos-app voxmacs-test--plist-without-mic
    (let ((voxmacs-macos-check nil))
      (voxmacs-test-with-helper (list voxmacs-test--hello voxmacs-test--ready)
        (voxmacs-test--wait (lambda () (eq (voxmacs-status) 'awake)))))))

(ert-deftest voxmacs-macos-warns-that-the-terminal-gets-the-microphone ()
  (let ((system-type 'darwin)
        (initial-window-system nil)
        (messages nil))
    (cl-letf (((symbol-function 'message)
               (lambda (fmt &rest args) (push (apply #'format fmt args) messages))))
      (voxmacs-test-with-helper (list voxmacs-test--hello voxmacs-test--ready)
        (voxmacs-test--wait (lambda () (eq (voxmacs-status) 'awake)))))
    (should (seq-find (lambda (m) (string-match-p "microphone to your terminal" m)) messages))))

(defun voxmacs-test--messages-when-killed (signal)
  "Messages shown when the fake helper kills itself with SIGNAL."
  (let ((messages nil))
    (cl-letf (((symbol-function 'message)
               (lambda (fmt &rest args) (push (apply #'format fmt args) messages))))
      (voxmacs-test-with-helper (list voxmacs-test--hello voxmacs-test--ready '((wait_vocab . 1)) `((signal . ,signal)))
        (voxmacs-test--wait (lambda () (not (voxmacs-running-p))))
        (voxmacs-test--settle)))
    messages))

(ert-deftest voxmacs-macos-explains-a-helper-killed-for-the-missing-key ()
  (voxmacs-test-with-macos-app voxmacs-test--plist-without-mic
    (let* ((voxmacs-macos-check nil)
           (messages (voxmacs-test--messages-when-killed 6)))
      (should (seq-find (lambda (m) (string-match-p "NSMicrophoneUsageDescription.*voxmacs-log" m)) messages)))))

(ert-deftest voxmacs-macos-reports-other-aborts-as-crashes ()
  (voxmacs-test-with-macos-app voxmacs-test--plist-with-mic
    (let ((messages (voxmacs-test--messages-when-killed 6)))
      (should-not (seq-find (lambda (m) (string-match-p "NSMicrophoneUsageDescription" m)) messages))
      (should (seq-find (lambda (m) (string-match-p "exited unexpectedly" m)) messages)))))

(ert-deftest voxmacs-bridge-off-shuts-the-helper-down ()
  (voxmacs-test-with-helper (list voxmacs-test--hello voxmacs-test--ready)
    (voxmacs-test--wait (lambda () (eq (voxmacs-status) 'awake)))
    (voxmacs--stop)
    (should (eq (voxmacs-status) 'off))
    (should (equal (alist-get 'type (car (last (funcall received)))) "shutdown"))))

(ert-deftest voxmacs-bridge-quitting-emacs-removes-hats-then-shuts-the-helper-down ()
  (voxmacs-test-with-helper (list voxmacs-test--hello voxmacs-test--ready)
    (voxmacs-test--wait (lambda () (eq (voxmacs-status) 'awake)))
    (voxmacs-mode 1)
    (let (hats-at-shutdown)
      (cl-letf* ((send (symbol-function 'voxmacs--send))
                 ((symbol-function 'voxmacs--send)
                  (lambda (msg)
                    (when (equal (alist-get 'type msg) "shutdown")
                      (setq hats-at-shutdown (list global-hatty-mode)))
                    (funcall send msg))))
        (unwind-protect (run-hooks 'kill-emacs-hook)
          (voxmacs-mode -1)))
      (should (equal hats-at-shutdown '(nil))))
    (should (eq (voxmacs-status) 'off))
    (should (equal (alist-get 'type (car (last (funcall received)))) "shutdown"))))

(ert-deftest voxmacs-quitting-emacs-removes-hats-without-the-helper ()
  (cl-letf (((symbol-function 'voxmacs--stop) #'ignore))
    (save-window-excursion
      (voxmacs-tutorial)
      (unwind-protect
          (progn
            (should hatty-mode)
            (run-hooks 'kill-emacs-hook)
            (should-not global-hatty-mode)
            (should-not hatty-mode))
        (voxmacs-mode -1)
        (kill-buffer "*voxmacs tutorial*")))))

(ert-deftest voxmacs-bridge-handles-split-and-joined-lines ()
  (with-temp-buffer
    (let ((proc (make-pipe-process :name "dummy" :noquery t))
          (seen nil))
      (unwind-protect
          (let ((voxmacs-event-functions (list (lambda (m) (push (alist-get 'type m) seen)))))
            (voxmacs--filter proc "{\"type\":\"a\"}\n{\"ty")
            (voxmacs--filter proc "pe\":\"b\"}\nnot json\n{\"type\":\"c\",\"extra\":1}\n")
            (should (equal (nreverse seen) '("a" "b" "c"))))
        (delete-process proc)))))

(ert-deftest voxmacs-record-session-keeps-the-running-mode ()
  (let* ((voxmacs-record-directory (make-temp-file "voxmacs-rec" t))
         (file (make-temp-file "voxmacs-scenario" nil ".json"
                               (json-serialize (vector voxmacs-test--hello voxmacs-test--ready))))
         (voxmacs-helper-program voxmacs-test--fake)
         (voxmacs-helper-args (list file))
         (shapes hatty-shapes))
    (unwind-protect
        (voxmacs-test-with-buffer "alpha beta\n" nil
          (voxmacs-mode 1)
          (voxmacs-record-session)
          (voxmacs-record-session)
          (voxmacs-mode -1)
          (should (equal hatty-shapes shapes)))
      (voxmacs-mode -1)
      (setq hatty-shapes shapes)
      (delete-directory voxmacs-record-directory t))))

(ert-deftest voxmacs-record-session-saves-before-after-and-events ()
  (let* ((voxmacs-record-directory (make-temp-file "voxmacs-rec" t))
         (scenario (list voxmacs-test--hello voxmacs-test--ready '((wait_vocab . 1))
                         (voxmacs-test--phrase "chuck blue bomb")))
         (file (make-temp-file "voxmacs-scenario" nil ".json" (json-serialize (vconcat scenario))))
         (voxmacs-helper-program voxmacs-test--fake)
         (voxmacs-helper-args (list file)))
    (unwind-protect
        (voxmacs-test-with-buffer "alpha beta gamma\n" '(("blue" ?b 7))
          (hatty-mode 1)
          (hatty-reallocate)
          (cl-letf (((symbol-function 'voxmacs-mode) #'ignore))
            (voxmacs-record-session)
            (voxmacs-test--wait (lambda () (equal (buffer-string) "alpha gamma\n")))
            (voxmacs-record-session))
          (let ((dir (car (directory-files voxmacs-record-directory t "^[0-9]"))))
            (should (equal (with-temp-buffer (insert-file-contents (expand-file-name "before.txt" dir)) (buffer-string))
                           "alpha beta gamma\n"))
            (should (equal (with-temp-buffer (insert-file-contents (expand-file-name "after.txt" dir)) (buffer-string))
                           "alpha gamma\n"))
            (should (string-match-p "chuck blue bomb"
                                    (with-temp-buffer (insert-file-contents (expand-file-name "events.jsonl" dir)) (buffer-string))))
            (should (length= (with-temp-buffer (insert-file-contents (expand-file-name "hats.json" dir))
                                               (json-parse-buffer))
                             3))
            (should (equal voxmacs-helper-args (list file)))))
      (delete-directory voxmacs-record-directory t))))

;;;; Log

(defun voxmacs-test--log ()
  (with-current-buffer (get-buffer-create "*voxmacs-log*") (buffer-string)))

(defmacro voxmacs-test-with-fresh-log (&rest body)
  `(progn (when (get-buffer "*voxmacs-log*") (kill-buffer "*voxmacs-log*"))
          ,@body))

(ert-deftest voxmacs-log-summarizes-vocabularies ()
  (voxmacs-test-with-fresh-log
   (voxmacs-test-with-helper (list voxmacs-test--hello voxmacs-test--ready '((wait_vocab . 1)))
     (voxmacs-test--wait (lambda () (eq (voxmacs-status) 'awake)))
     (let ((line (seq-find (lambda (l) (string-search "set_vocabulary" l))
                           (split-string (voxmacs-test--log) "\n"))))
       (should (string-match-p "\"name\":\"awake\".*grammar: [0-9]+ bytes" line))
       (should-not (string-search "<emacs>" line))))))

(ert-deftest voxmacs-log-keeps-the-helper-stderr ()
  (voxmacs-test-with-fresh-log
   (voxmacs-test-with-helper (list voxmacs-test--hello '((stderr . "model failed to load")) '((exit . 1)))
     ;; stderr is its own pipe, so it can be read after the exit.
     (voxmacs-test--wait (lambda () (and (not (voxmacs-running-p))
                                         (string-search "model failed to load" (voxmacs-test--log))))))))

(ert-deftest voxmacs-log-drops-the-oldest-lines ()
  (voxmacs-test-with-fresh-log
   (let ((voxmacs-log-max-size 2000))
     (voxmacs-test-with-helper
         (append (list voxmacs-test--hello)
                 (mapcar (lambda (i) `((stderr . ,(format "line %03d %s" i (make-string 40 ?x)))))
                         (number-sequence 1 200))
                 '(((exit . 0))))
       (voxmacs-test--wait (lambda () (string-search "line 200" (voxmacs-test--log))))
       (let ((log (voxmacs-test--log)))
         (should (<= (length log) 2000))
         (should-not (string-search "line 001" log))
         (should (string-match-p "\\`[0-9:.]+ " log)))))))

(ert-deftest voxmacs-bridge-switches-the-vocabulary-with-the-speech-mode ()
  (voxmacs-test-with-helper (list '((emit . ((type . "hello") (protocol . 1) (dictation . t))))
                                  voxmacs-test--ready '((wait_vocab . 1))
                                  (voxmacs-test--phrase "dictation mode") '((wait_vocab . 2))
                                  (voxmacs-test--phrase "see you") (voxmacs-test--phrase "command mode")
                                  '((wait_vocab . 3)) (voxmacs-test--phrase "hello again"))
    (goto-char (point-max))
    (voxmacs-test--wait (lambda () (= 3 (length (funcall received)))))
    (voxmacs-test--settle)
    (should (equal (mapcar (lambda (m) (alist-get 'name m)) (funcall received)) '("awake" "dictation" "awake")))
    (should (equal (buffer-string) "alpha beta gamma\nsee you"))))

(ert-deftest voxmacs-bridge-switches-the-vocabulary-when-a-command-changes-the-mode ()
  (voxmacs-test-with-helper (list voxmacs-test--hello voxmacs-test--ready '((wait_vocab . 2)))
    (voxmacs-test--wait (lambda () (= 1 (length (funcall received)))))
    (let ((overriding-terminal-local-map (define-keymap "<voxmacs-test-elisp>" #'emacs-lisp-mode)))
      (execute-kbd-macro [voxmacs-test-elisp]))
    (voxmacs-test--wait (lambda () (= 2 (length (funcall received)))))
    (should (equal (mapcar (lambda (m) (alist-get 'name m)) (funcall received)) '("awake" "code")))))

(ert-deftest voxmacs-bridge-sends-the-vocabulary-once-when-ready ()
  "Even when a slot's words change as the helper starts."
  (let ((voxmacs--slot-providers (cons (cons "voxmacs-test-slot" (lambda () '("frob"))) voxmacs--slot-providers)))
    (unwind-protect
        (voxmacs-test-with-helper (list voxmacs-test--hello voxmacs-test--ready '((wait_vocab . 1)))
          (voxmacs-test--wait (lambda () (eq (voxmacs-status) 'awake)))
          (voxmacs-test--settle)
          (should (= 1 (length (funcall received)))))
      (voxmacs-grammar-unset-runtime-slots '("voxmacs-test-slot")))))

(ert-deftest voxmacs-bridge-refuses-dictation-without-the-model ()
  (voxmacs-test-with-helper (list voxmacs-test--hello voxmacs-test--ready '((wait_vocab . 1))
                                  (voxmacs-test--phrase "dictation mode") '((emit . ((type . "marker")))))
    (voxmacs-test--wait (lambda () (eq (voxmacs-status) 'awake)))
    (voxmacs-test--settle)
    (should (eq voxmacs-speech-mode 'command))
    (should (= 1 (length (funcall received))))))

(ert-deftest voxmacs-loading-changes-nothing-until-the-mode-is-on ()
  (let* ((check "(progn (require 'voxmacs)
                         (prin1 (list (key-binding [voxmacs-say]) (memq #'voxmacs--before-exit kill-emacs-hook)
                                      (memq #'voxmacs-commands--after-load after-load-functions)
                                      (memq #'voxmacs-voice-command mc--default-cmds-to-run-once)
                                      phony-mode phony-recognition-engine (not (eq phony-ast-evaluation-function #'phony-generate-event))
                                      (voxmacs-compat-module-enabled-p 'voxmacs)))
                         (voxmacs-mode 1)
                         (prin1 (and (key-binding [voxmacs-say]) (memq #'voxmacs-say-chuck mc--default-cmds-to-run-once) t))
                         (voxmacs-mode -1)
                         (prin1 (list (key-binding [voxmacs-say]) (memq #'voxmacs--before-exit kill-emacs-hook)
                                      (memq #'voxmacs-say-chuck mc--default-cmds-to-run-once))))")
         (out (with-output-to-string
                (apply #'call-process (expand-file-name invocation-name invocation-directory) nil standard-output nil
                       "-Q" "-batch" (append (mapcan (lambda (dir) (list "-L" dir)) load-path)
                                             (list "--eval" check))))))
    (should (string-suffix-p "(nil nil nil nil nil nil nil nil)t(nil nil nil)" (string-trim out)))))
