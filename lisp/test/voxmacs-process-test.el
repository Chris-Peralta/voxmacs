;;; voxmacs-process-test.el --- Bridge tests against a fake helper -*- lexical-binding: t -*-

(require 'voxmacs-test-helpers)

(defconst voxmacs-test--fake
  (expand-file-name "fake-voiced.py" (file-name-directory (or load-file-name buffer-file-name))))

;; The fake helper is no Incant.app, which macOS's daemon must be.
(setq voxmacs-helper-transport 'stdio)

(defun voxmacs-test--phrase (text)
  "A phrase request for TEXT, whose commands voxmacs parses itself."
  `((phrase . ((text . ,text) (commands . [])))))

(defun voxmacs-test--state (&rest state)
  `((emit . ((method . "state")
             (params . ((asleep . ,(if (plist-get state :asleep) t :false))
                        (muted . ,(if (plist-get state :muted) t :false))
                        (pushToTalk . :false) (held . :false) (microphone . "")))))))

(defconst voxmacs-test--listening '((wait_for . "setContext")))

(defun voxmacs-test--received (file)
  "The messages the fake helper replaying FILE got, oldest first."
  (with-temp-buffer
    (when (file-exists-p (concat file ".received"))
      (insert-file-contents (concat file ".received")))
    (mapcar (lambda (l) (json-parse-string l :object-type 'alist :null-object nil :false-object nil))
            (split-string (buffer-string) "\n" t))))

(defmacro voxmacs-test-with-helper (scenario &rest body)
  "Run BODY with the fake helper replaying SCENARIO in a pinned test buffer.
Inside BODY, (sent METHOD) returns the params of each message METHOD the
helper got, and `received' all of them."
  (declare (indent 1))
  `(let* ((file (make-temp-file "voxmacs-scenario" nil ".json"
                                (json-serialize (vconcat ,scenario))))
          (voxmacs-helper-program voxmacs-test--fake)
          (voxmacs-helper-args (list file))
          (received (lambda () (voxmacs-test--received file)))
          (sent (lambda (method)
                  (mapcar (lambda (m) (alist-get 'params m))
                          (seq-filter (lambda (m) (equal (alist-get 'method m) method)) (funcall received))))))
     (ignore sent)
     (unwind-protect
         (voxmacs-test-with-buffer "alpha beta gamma\n" '(("default" ?a 1) ("blue" ?b 7) ("default" ?g 12))
           (add-hook 'voxmacs-state-change-functions #'voxmacs--on-state-change)
           (add-hook 'post-command-hook #'voxmacs--after-command)
           (voxmacs--start)
           ,@body)
       (remove-hook 'voxmacs-state-change-functions #'voxmacs--on-state-change)
       (remove-hook 'post-command-hook #'voxmacs--after-command)
       (voxmacs--stop)
       (delete-file file)
       (ignore-errors (delete-file (concat file ".received"))))))

(defun voxmacs-test--wait (pred &optional seconds)
  (with-timeout ((or seconds 5) (error "Timed out waiting"))
    (while (not (funcall pred))
      (accept-process-output nil 0.02)
      (when unread-command-events (voxmacs-test--command-loop)))))

(define-minor-mode voxmacs-test-warm-mode "For tests.")

(defun voxmacs-test--settle () (dotimes (_ 10) (accept-process-output nil 0.02)))

(defun voxmacs-test--contexts (sent)
  "The vocabularies the helper was told to listen with, by SENT."
  (mapcar (lambda (p) (aref (alist-get 'grammars p) 0)) (funcall sent "setContext")))

(defun voxmacs-test--fields (sent method field)
  "The values of FIELD in the METHOD messages, by SENT, that hold it."
  (mapcar (lambda (p) (alist-get field p))
          (seq-filter (lambda (p) (assq field p)) (funcall sent method))))

(defun voxmacs-test--answers (received)
  "The client's answers in RECEIVED, each (ID RESULT ERROR-MESSAGE)."
  (mapcar (lambda (m) (list (alist-get 'id m) (alist-get 'result m) (alist-get 'message (alist-get 'error m))))
          (seq-remove (lambda (m) (alist-get 'method m)) (funcall received))))

(ert-deftest voxmacs-bridge-starts-awake-and-answers-phrases-once-they-ran ()
  (voxmacs-test-with-helper (list voxmacs-test--listening (voxmacs-test--phrase "chuck blue bomb")
                                  (voxmacs-test--phrase "chuck blue air"))
    (voxmacs-test--wait (lambda () (= 2 (length (voxmacs-test--answers received)))))
    (should (equal (buffer-string) "alpha gamma\n"))
    (should (eq (voxmacs-status) 'awake))
    (let ((init (car (funcall sent "initialize"))))
      (should (equal (alist-get 'protocolVersion init) voxmacs-protocol-version)))
    (should (equal (alist-get 'name (car (funcall sent "setGrammar"))) "awake"))
    (should (equal (voxmacs-test--contexts sent) '("awake")))
    (pcase-let ((`((,_ nil ,ran) (,_ nil ,refusal))
                 (sort (voxmacs-test--answers received) :key #'car)))
      (should-not ran)
      (should (string-match-p "air" refusal)))))

;; Errors when run, from the command loop.
(defun voxmacs-test-refuses () (interactive) (user-error "Nothing to refuse"))

(ert-deftest voxmacs-bridge-answers-a-command-run-from-the-command-loop-once-it-ran ()
  (unwind-protect
      (progn
        (voxmacs-define-commands 'voxmacs-test '(("refuse now" voxmacs-test-refuses) ("stay put" ignore)))
        (voxmacs-test-with-helper (list voxmacs-test--listening (voxmacs-test--phrase "refuse now")
                                        (voxmacs-test--phrase "stay put"))
          ;; The command loop reports the error, as Emacs's would.
          (while (condition-case nil
                     (progn (voxmacs-test--wait (lambda () (= 2 (length (voxmacs-test--answers received))))) nil)
                   (user-error t)))
          (pcase-let ((`((,_ nil ,refusal) (,_ nil ,ran))
                       (sort (voxmacs-test--answers received) :key #'car)))
            (should (equal refusal "Nothing to refuse"))
            (should-not ran))))
    (voxmacs-define-commands 'voxmacs-test nil)))

(ert-deftest voxmacs-bridge-drops-phrases-heard-before-it-listened-otherwise ()
  (voxmacs-test-with-helper (list voxmacs-test--listening '((wait_for . "set:asleep"))
                                  `((phrase . ((text . "chuck blue bomb")
                                               (commands . [((words . "chuck blue bomb")
                                                             (command . ((grammar . "awake"))))])))))
    (voxmacs-test--wait (lambda () (eq (voxmacs-status) 'awake)))
    (voxmacs-sleep)
    (voxmacs-test--wait (lambda () (voxmacs-test--answers received)))
    (should (string-match-p "dropped" (nth 2 (car (voxmacs-test--answers received)))))
    (should (equal (buffer-string) "alpha beta gamma\n"))))

(ert-deftest voxmacs-bridge-listens-for-emacs-command-names ()
  (voxmacs-test-with-helper (list voxmacs-test--listening)
    (voxmacs-test--wait (lambda () (eq (voxmacs-status) 'awake)))
    (let* ((grammar (alist-get 'grammar (car (funcall sent "setGrammar"))))
           (names (alist-get 'emacs (alist-get 'lists grammar))))
      (should (seq-some (lambda (tm) (equal (alist-get 'text tm) "{run} <emacs>")) (alist-get 'templates grammar)))
      (should (seq-contains-p names "save buffer"))
      (should-not (seq-contains-p names "voxmacs test internal")))))

(ert-deftest voxmacs-bridge-sends-changed-runtime-slots-alone ()
  (voxmacs-test-with-helper (list voxmacs-test--listening)
    (voxmacs-test--wait (lambda () (eq (voxmacs-status) 'awake)))
    ;; Whatever earlier tests changed goes first.
    (voxmacs--send-vocabulary)
    (voxmacs-test--settle)
    (let ((grammars (length (funcall sent "setGrammar")))
          (lists (length (voxmacs-test--fields sent "updateGrammar" 'lists))))
      (unwind-protect
          (progn
            (voxmacs-define-commands 'voxmacs-test-slot-commands '(("shout here" ignore)))
            (voxmacs--send-vocabulary)
            (voxmacs-test--wait (lambda () (> (length (voxmacs-test--fields sent "updateGrammar" 'lists)) lists)))
            (let ((change (car (last (seq-filter (lambda (p) (assq 'lists p)) (funcall sent "updateGrammar"))))))
              (should (equal (alist-get 'name change) "awake"))
              (should (equal (mapcar #'car (alist-get 'lists change)) '(customcommand)))
              (should (seq-contains-p (alist-get 'customcommand (alist-get 'lists change)) "shout here")))
            (let ((voxmacs-grammar-change-hook nil))
              (voxmacs-define-commands 'voxmacs-test-slot-commands '(("whisper here" ignore)))
              (voxmacs-define-actions 'voxmacs-test-slot-actions '(("spread" upcase-region))))
            (voxmacs--send-vocabulary)
            (voxmacs-test--wait (lambda () (> (length (voxmacs-test--fields sent "updateGrammar" 'lists)) (1+ lists))))
            (let ((change (car (last (voxmacs-test--fields sent "updateGrammar" 'lists)))))
              (should (= 2 (length change))))
            (should (= grammars (length (funcall sent "setGrammar")))))
        (voxmacs-define-commands 'voxmacs-test-slot-commands nil)
        (voxmacs-define-actions 'voxmacs-test-slot-actions nil)))))

(ert-deftest voxmacs-bridge-sends-the-whole-grammar-after-a-refused-change ()
  (voxmacs-test-with-helper (list '((refuse . ((updateGrammar:lists . "cannot build")))) voxmacs-test--listening)
    (voxmacs-test--wait (lambda () (eq (voxmacs-status) 'awake)))
    (voxmacs--send-vocabulary)
    (voxmacs-test--settle)
    (let ((grammars (length (funcall sent "setGrammar")))
          (lists (length (voxmacs-test--fields sent "updateGrammar" 'lists))))
      (unwind-protect
          (progn
            (voxmacs-define-commands 'voxmacs-test-slot-commands '(("shout here" ignore)))
            (voxmacs--send-vocabulary)
            (voxmacs-test--wait (lambda () (> (length (voxmacs-test--fields sent "updateGrammar" 'lists)) lists)))
            (voxmacs-test--settle)
            ;; Refused again if sent again: nothing goes until it changes.
            (voxmacs--send-vocabulary)
            (voxmacs-test--settle)
            (should (= (1+ lists) (length (voxmacs-test--fields sent "updateGrammar" 'lists))))
            (should (= grammars (length (funcall sent "setGrammar"))))
            (voxmacs-define-commands 'voxmacs-test-slot-commands '(("whisper here" ignore)))
            (voxmacs--send-vocabulary)
            (voxmacs-test--wait (lambda () (> (length (funcall sent "setGrammar")) grammars)))
            (should (= (1+ lists) (length (voxmacs-test--fields sent "updateGrammar" 'lists)))))
        (voxmacs-define-commands 'voxmacs-test-slot-commands nil)))))

(ert-deftest voxmacs-bridge-sends-again-a-change-taken-back ()
  (voxmacs-test-with-helper (list '((refuse_once . ((setGrammar . -32003)))) voxmacs-test--listening)
    (voxmacs-test--wait (lambda () (>= (length (funcall sent "setGrammar")) 2)))))

(ert-deftest voxmacs-bridge-builds-ahead-the-words-of-a-mode-that-is-off ()
  (voxmacs-test-with-helper (list voxmacs-test--listening)
    (voxmacs-test--wait (lambda () voxmacs--listening))
    (unwind-protect
        (progn
          (voxmacs-define-commands 'voxmacs-test '(("shout here" ignore)) :when 'voxmacs-test-warm-mode)
          (voxmacs--warm)
          (voxmacs-test--wait (lambda () (funcall sent "warmContext")))
          (let* ((warmed (aref (aref (alist-get 'contexts (car (funcall sent "warmContext"))) 0) 0))
                 (grammar (seq-find (lambda (p) (equal (alist-get 'name p) warmed)) (funcall sent "setGrammar"))))
            (should (seq-contains-p (alist-get 'customcommand (alist-get 'lists (alist-get 'grammar grammar)))
                                    "shout here")))
          (should (equal (voxmacs-test--contexts sent) '("awake")))
          (should-not (member "shout here" (cdr (assoc "customcommand" voxmacs-grammar--runtime-slots)))))
      (voxmacs-define-commands 'voxmacs-test nil))))

(ert-deftest voxmacs-bridge-builds-ahead-the-other-speech-modes ()
  (voxmacs-test-with-helper (list '((initialize . ((capabilities . ((recognizer . "fake") (dictation . t))))))
                                  voxmacs-test--listening)
    (voxmacs-test--wait (lambda () voxmacs--listening))
    (let ((voxmacs--speech-modes-used nil))
      (voxmacs--warm)
      (should-not (seq-some (lambda (p) (member (alist-get 'name p) '("dictation" "mixed")))
                            (funcall sent "setGrammar")))
      (unwind-protect
          (progn
            (voxmacs-set-speech-mode 'mixed)
            (voxmacs-set-speech-mode 'command)
            (voxmacs-test--settle)
            (voxmacs--warm)
            (voxmacs-test--wait (lambda () (funcall sent "warmContext")))
            (should (member ["dictation"] (append (alist-get 'contexts (car (last (funcall sent "warmContext")))) nil)))
            (let ((grammars (length (funcall sent "setGrammar"))))
              (voxmacs-set-speech-mode 'dictation)
              (voxmacs-test--wait (lambda () (member "dictation" (voxmacs-test--contexts sent))))
              (should (= grammars (length (funcall sent "setGrammar"))))))
        (voxmacs-set-speech-mode 'command)))))

(defvar voxmacs-test-warm-mode-map (make-sparse-keymap))
(defun voxmacs-test-warm-hello () (interactive))
(defun voxmacs-test-warm-later () (interactive))

(ert-deftest voxmacs-bridge-builds-ahead-a-family-but-reads-its-keymap-when-its-mode-is-on ()
  (voxmacs-test-with-helper (list voxmacs-test--listening)
    (voxmacs-test--wait (lambda () voxmacs--listening))
    (define-key voxmacs-test-warm-mode-map "a" #'voxmacs-test-warm-hello)
    (unwind-protect
        (progn
          (voxmacs-define-family "warming" 'voxmacs-test-warm-mode "voxmacs-test-warm-")
          (let ((voxmacs-warm-count 100)) (voxmacs--warm))
          (voxmacs-test--wait
           (lambda ()
             (seq-some (lambda (p)
                         (seq-contains-p (alist-get 'customcommand (alist-get 'lists (alist-get 'grammar p)))
                                         "warming hello"))
                       (funcall sent "setGrammar"))))
          (define-key voxmacs-test-warm-mode-map "b" #'voxmacs-test-warm-later)
          (with-temp-buffer
            (set-window-buffer nil (current-buffer))
            (voxmacs-test-warm-mode 1)
            (voxmacs--update-slots)
            (should (voxmacs-parse "warming later" 'awake))))
      (setq voxmacs-test-warm-mode-map (make-sparse-keymap))
      (voxmacs-define-family "warming" 'voxmacs-test-warm-mode "voxmacs-test-warm-")
      (setq voxmacs--families (assq-delete-all 'voxmacs-test-warm-mode voxmacs--families)))))

(ert-deftest voxmacs-bridge-stops-a-helper-that-refuses-its-versions ()
  (voxmacs-test-with-helper '(((initialize_error . "this engine speaks protocol 4")))
    (let ((messages (voxmacs-test-messages
                     (voxmacs-test--wait (lambda () (not (voxmacs-running-p)))))))
      (should (seq-find (lambda (m) (string-search "protocol 4" m)) messages)))
    (should (eq (voxmacs-status) 'off))
    (should-not (funcall sent "setGrammar"))))

(ert-deftest voxmacs-bridge-follows-the-helpers-sleep ()
  (voxmacs-test-with-helper (list voxmacs-test--listening (voxmacs-test--state :asleep t)
                                  '((wait_for . "set:asleep")) (voxmacs-test--state))
    (voxmacs-test--wait (lambda () (eq (voxmacs-status) 'asleep)))
    ;; The helper hears asleep with its own grammar.
    (should (equal (voxmacs-test--contexts sent) '("awake")))
    (should-not (voxmacs-test--fields sent "set" 'asleep))
    (voxmacs-wake)
    (voxmacs-test--wait (lambda () (equal (voxmacs-test--fields sent "set" 'asleep) '(nil))))
    (voxmacs-sleep)
    (voxmacs-test--wait (lambda () (equal (voxmacs-test--fields sent "set" 'asleep) '(nil t))))))

(ert-deftest voxmacs-bridge-shows-the-microphone-muted ()
  (voxmacs-test-with-helper (list voxmacs-test--listening '((wait_for . "set:muted"))
                                  (voxmacs-test--state :muted t))
    (voxmacs-test--wait (lambda () (eq (voxmacs-status) 'awake)))
    (voxmacs-toggle-mute)
    (voxmacs-test--wait (lambda () (eq (voxmacs-status) 'muted)))
    (voxmacs-hold)
    (voxmacs-release)
    (voxmacs-test--wait (lambda () (= 2 (length (voxmacs-test--fields sent "set" 'held)))))
    (should (equal (voxmacs-test--fields sent "set" 'held) '(t nil)))))

(ert-deftest voxmacs-select-microphone-asks-the-helper-and-sends-the-choice ()
  (voxmacs-test-with-helper (list '((replies . ((listMicrophones . ((devices . [((id . "USB headset") (name . "USB headset"))
                                                                                  ((id . "Built-in") (name . "Built-in") (default . t))])
                                                                       (chosen . ""))))))
                                  voxmacs-test--listening)
    (voxmacs-test--wait (lambda () (eq (voxmacs-status) 'awake)))
    (let (offered)
      (cl-letf (((symbol-function 'completing-read)
                 (lambda (_prompt names &rest _) (setq offered names) "USB headset")))
        (voxmacs-select-microphone))
      (should (equal offered '("System default" "USB headset" "Built-in"))))
    (voxmacs-test--wait (lambda () (funcall sent "setMicrophone")))
    (should (equal (funcall sent "setMicrophone") '(((id . "USB headset")))))))

(ert-deftest voxmacs-bridge-surfaces-helper-errors ()
  (voxmacs-test-with-helper (list '((emit . ((method . "log")
                                             (params . ((level . "error") (code . "mic_unavailable") (message . "no device")))))))
    (let ((messages nil))
      (cl-letf (((symbol-function 'message)
                 (lambda (fmt &rest args) (push (apply #'format fmt args) messages))))
        (voxmacs-test--wait (lambda () (seq-find (lambda (m) (string-match-p "mic_unavailable" m)) messages)))))))

(defun voxmacs-test--level (&rest problems)
  "A startup report, or with a first argument of `check' a requested one."
  `((emit . ((method . "audioLevel")
             (params . ((requested . ,(if (eq (car problems) 'check) (progn (pop problems) t) :false))
                        (peakDb . -3.0) (speechDb . -20.5) (noiseDb . -61.0) (clipped . 0.0)
                        (problems . ,(vconcat problems))))))))

(defmacro voxmacs-test-messages (&rest body)
  "Run BODY, then return the messages it showed, oldest first."
  `(let ((messages nil))
     (cl-letf (((symbol-function 'message)
                (lambda (fmt &rest args) (when fmt (push (apply #'format fmt args) messages)))))
       ,@body)
     (nreverse messages)))

(ert-deftest voxmacs-bridge-warns-of-a-poor-microphone-at-startup ()
  (voxmacs-test-with-helper (list voxmacs-test--listening (voxmacs-test--level "clipping" "no_speech"))
    (should (member "voxmacs: microphone: it clips: lower the input volume (M-x voxmacs-check-microphone measures again)"
                    (voxmacs-test-messages
                     (voxmacs-test--wait (lambda () (seq-find (lambda (m) (string-search "clips" m)) messages))))))))

(ert-deftest voxmacs-bridge-says-nothing-of-a-silent-start ()
  (voxmacs-test-with-helper (list voxmacs-test--listening (voxmacs-test--level "no_speech") '((stderr . "done")))
    (should-not (seq-find (lambda (m) (string-search "microphone" m))
                          (voxmacs-test-messages
                           (voxmacs-test--wait (lambda ()
                                                 (with-current-buffer "*voxmacs-log*"
                                                   (string-search "stderr done" (buffer-string))))))))))

(ert-deftest voxmacs-check-microphone-reports-what-the-helper-measured ()
  (voxmacs-test-with-helper (list voxmacs-test--listening
                                  ;; The startup report crosses the request.
                                  '((wait_for . "checkAudio")) (voxmacs-test--level "no_speech")
                                  (voxmacs-test--level 'check))
    (voxmacs-test--wait (lambda () (eq (voxmacs-status) 'awake)))
    (should (member "voxmacs: microphone speech -20.5 dBFS, noise -61.0 dBFS: fine"
                    (voxmacs-test-messages
                     (voxmacs-check-microphone)
                     (voxmacs-test--wait (lambda () (seq-find (lambda (m) (string-search "fine" m)) messages))))))))

(ert-deftest voxmacs-check-microphone-gives-up-without-a-report ()
  (voxmacs-test-with-helper (list voxmacs-test--listening)
    (voxmacs-test--wait (lambda () (eq (voxmacs-status) 'awake)))
    (let ((voxmacs--level-timeout 0.2))
      (voxmacs-test-messages
       (voxmacs-check-microphone)
       (voxmacs-test--wait (lambda () (seq-find (lambda (m) (string-search "too little audio" m)) messages)))))))

(ert-deftest voxmacs-normalize-microphone-reaches-the-helper-and-restarts-it ()
  (let ((voxmacs-normalize-microphone t))
    (voxmacs-test-with-helper (list voxmacs-test--listening)
      (voxmacs-test--wait (lambda () (eq (voxmacs-status) 'awake)))
      (voxmacs-sleep)
      (let ((first (jsonrpc--process voxmacs--connection)))
        (should-not (member "-front-end" (process-command first)))
        (setopt voxmacs-normalize-microphone nil)
        (should-not (process-live-p first))
        (should (equal (cadr (member "-front-end" (process-command (jsonrpc--process voxmacs--connection)))) "none"))
        (should (eq voxmacs-state 'asleep))))))

(ert-deftest voxmacs-bridge-reports-crashes ()
  (voxmacs-test-with-helper (list voxmacs-test--listening '((exit . 3)))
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
          (voxmacs-helper-transport 'stdio)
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
    (let ((err (should-error (voxmacs-test-with-helper nil nil)
                             :type 'user-error)))
      (should (string-match-p "NSMicrophoneUsageDescription" (cadr err))))
    (should (eq (voxmacs-status) 'off))))

(ert-deftest voxmacs-macos-starts-an-app-with-the-microphone-key ()
  (voxmacs-test-with-macos-app voxmacs-test--plist-with-mic
    (voxmacs-test-with-helper (list voxmacs-test--listening)
      (voxmacs-test--wait (lambda () (eq (voxmacs-status) 'awake))))))

(defmacro voxmacs-test-with-fake-app (&rest body)
  "Run BODY with the fake helper inside an Incant.app, as macOS's daemon must be."
  (declare (indent 0))
  `(let* ((dir (make-temp-file "voxmacs-helper" t))
          (fake voxmacs-test--fake)
          (voxmacs-test--fake (expand-file-name "Incant.app/Contents/MacOS/incant" dir)))
     (unwind-protect
         (progn
           (make-directory (file-name-directory voxmacs-test--fake) t)
           (copy-file fake voxmacs-test--fake)
           ,@body)
       (delete-directory dir t))))

(ert-deftest voxmacs-macos-daemon-needs-no-microphone-key-in-emacs ()
  "Incant.app holds the microphone permission, not this Emacs's app."
  (voxmacs-test-with-fake-app
    (voxmacs-test-with-macos-app voxmacs-test--plist-without-mic
      (let ((voxmacs-helper-transport 'daemon))
        (voxmacs-test-with-helper (list voxmacs-test--listening)
          (voxmacs-test--wait (lambda () (eq (voxmacs-status) 'awake)))
          (should (equal (nth 1 (process-command (jsonrpc--process voxmacs--connection))) "connect")))))))

(ert-deftest voxmacs-macos-check-can-be-turned-off ()
  (voxmacs-test-with-macos-app voxmacs-test--plist-without-mic
    (let ((voxmacs-macos-check nil))
      (voxmacs-test-with-helper (list voxmacs-test--listening)
        (voxmacs-test--wait (lambda () (eq (voxmacs-status) 'awake)))))))

(ert-deftest voxmacs-macos-warns-that-the-terminal-gets-the-microphone ()
  (let ((system-type 'darwin)
        (voxmacs-helper-transport 'stdio)
        (initial-window-system nil)
        (messages nil))
    (cl-letf (((symbol-function 'message)
               (lambda (fmt &rest args) (push (apply #'format fmt args) messages))))
      (voxmacs-test-with-helper (list voxmacs-test--listening)
        (voxmacs-test--wait (lambda () (eq (voxmacs-status) 'awake)))))
    (should (seq-find (lambda (m) (string-match-p "microphone to your terminal" m)) messages))))

(defun voxmacs-test--messages-when-killed (signal)
  "Messages shown when the fake helper kills itself with SIGNAL."
  (let ((messages nil))
    (cl-letf (((symbol-function 'message)
               (lambda (fmt &rest args) (push (apply #'format fmt args) messages))))
      (voxmacs-test-with-helper (list voxmacs-test--listening `((signal . ,signal)))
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

(ert-deftest voxmacs-bridge-off-leaves-the-daemon-running ()
  (voxmacs-test-with-fake-app
    (let ((voxmacs-helper-transport 'daemon))
      (voxmacs-test-with-helper (list voxmacs-test--listening)
        (voxmacs-test--wait (lambda () (eq (voxmacs-status) 'awake)))
        (let ((relay (jsonrpc--process voxmacs--connection)))
          (should (equal (nth 1 (process-command relay)) "connect"))
          (voxmacs--stop)
          (should-not (process-live-p relay)))
        (should (eq (voxmacs-status) 'off))
        (should-not (funcall sent "shutdown"))))))

(ert-deftest voxmacs-bridge-off-shuts-its-own-helper-down ()
  (let ((voxmacs-helper-transport 'stdio))
    (voxmacs-test-with-helper (list voxmacs-test--listening)
      (voxmacs-test--wait (lambda () (eq (voxmacs-status) 'awake)))
      (should (equal (nth 1 (process-command (jsonrpc--process voxmacs--connection))) "stdio"))
      (voxmacs--stop)
      (should (eq (voxmacs-status) 'off))
      (should (equal (alist-get 'method (car (last (funcall received)))) "shutdown")))))

(ert-deftest voxmacs-bridge-names-hats-as-they-were-at-its-first-phrase-of-an-utterance ()
  ;; "take air then focus browser then chuck blue bomb": the middle
  ;; command is another client's, and the blue hat moves meanwhile.
  (voxmacs-test-with-helper (list voxmacs-test--listening
                                  '((phrase . ((text . "take air") (commands . []) (chain . 5) (place . 0) (runs . 3))))
                                  '((wait_for . :null))
                                  '((sleep . 0.5))
                                  '((phrase . ((text . "chuck blue bomb") (commands . []) (chain . 5) (place . 2) (runs . 3)))))
    (save-excursion (goto-char (point-max)) (insert "bravo\n"))
    (voxmacs-test--wait (lambda () (voxmacs-test--answers received)))
    (setq voxmacs-hats-test-map '(("default" ?a 1) ("blue" ?b 18) ("default" ?g 12)))
    (voxmacs-test--wait (lambda () (= 2 (length (voxmacs-test--answers received)))))
    (should (equal (buffer-string) "alpha gamma\nbravo\n"))))

(ert-deftest voxmacs-bridge-names-hats-as-they-were-in-a-later-chain-of-an-utterance ()
  ;; "take air then focus browser then chuck blue bomb then chuck air":
  ;; voxmacs's second phrase is a chain of its own.
  (voxmacs-test-with-helper (list voxmacs-test--listening
                                  '((phrase . ((text . "take air") (commands . []) (chain . 5) (place . 0) (runs . 3))))
                                  '((wait_for . :null))
                                  '((sleep . 0.5))
                                  '((phrase . ((text . "chuck blue bomb then chuck air") (commands . [])
                                               (chain . 5) (place . 2) (runs . 3)))))
    (save-excursion (goto-char (point-max)) (insert "bravo\n"))
    (voxmacs-test--wait (lambda () (voxmacs-test--answers received)))
    (setq voxmacs-hats-test-map '(("default" ?a 1) ("blue" ?b 18) ("default" ?g 12)))
    (voxmacs-test--wait (lambda () (= 2 (length (voxmacs-test--answers received)))))
    (should (equal (buffer-string) "gamma\nbravo\n"))))

(ert-deftest voxmacs-bridge-keeps-an-utterances-hats-while-the-next-arrives ()
  ;; Utterance 5's last phrase waits to run when utterance 6, also
  ;; several clients', comes.
  (voxmacs-test-with-helper (list voxmacs-test--listening
                                  '((phrase . ((text . "take air") (commands . []) (chain . 5) (place . 0) (runs . 3))))
                                  '((wait_for . :null))
                                  '((sleep . 0.5))
                                  '((phrase . ((text . "chuck blue bomb") (commands . []) (chain . 5) (place . 2) (runs . 3))))
                                  '((phrase . ((text . "take gust") (commands . []) (chain . 6) (place . 0) (runs . 2)))))
    (save-excursion (goto-char (point-max)) (insert "bravo\n"))
    (voxmacs-test--wait (lambda () (voxmacs-test--answers received)))
    (setq voxmacs-hats-test-map '(("default" ?a 1) ("blue" ?b 18) ("default" ?g 12)))
    (voxmacs-test--wait (lambda () (= 3 (length (voxmacs-test--answers received)))))
    (should (equal (buffer-string) "alpha gamma\nbravo\n"))))

(ert-deftest voxmacs-macro-replays-a-later-phrase-with-the-hats-there-now ()
  ;; Recorded from an utterance whose hats voxmacs has since forgotten.
  (voxmacs-test-with-buffer "alpha bravo gamma\nbravo\n" '(("blue" ?b 7))
    (let ((recorded (voxmacs-hats-snapshot)))
      (voxmacs-release-snapshot recorded)
      (setq voxmacs-hats-test-map '(("blue" ?b 19)))
      (execute-kbd-macro (vector (list 'voxmacs-say "chuck blue bomb" (list :said nil :snapshot recorded))
                                 'voxmacs-test-end))
      (should (equal (buffer-string) "alpha bravo gamma\n")))))

(ert-deftest voxmacs-bridge-answers-run-once-the-command-it-read-ran ()
  ;; Speech after "run emacs lisp mode" is heard with the code words.
  (voxmacs-test-with-helper (list voxmacs-test--listening (voxmacs-test--phrase "run emacs lisp mode"))
    (with-timeout (5 (error "Timed out waiting"))
      (while (not unread-command-events) (accept-process-output nil 0.02)))
    (voxmacs-test--command-loop "go ahead")
    (voxmacs-test--wait (lambda () (voxmacs-test--answers received)))
    (let* ((all (funcall received))
           (answer (seq-position all (seq-find (lambda (m) (not (alist-get 'method m))) all)))
           (code (seq-position all (seq-find (lambda (m) (and (equal (alist-get 'method m) "setContext")
                                                               (equal (alist-get 'grammars (alist-get 'params m))
                                                                      ["code"])))
                                             all))))
      (should (eq major-mode 'emacs-lisp-mode))
      (should code)
      (should (< code answer)))))

(ert-deftest voxmacs-bridge-switches-the-users-rules-without-a-grammar ()
  (phony-defun voxmacs-test-snake "wiggle gadget" :interactive voxmacs-test-warm-mode (insert "_"))
  (unwind-protect
      (progn
        (voxmacs-grammar-sync-user (voxmacs-compat-grammar))
        (voxmacs-test-with-helper (list voxmacs-test--listening '((wait_for . "updateGrammar:off") (count . 2)))
          (voxmacs-test--wait (lambda () (voxmacs-test--fields sent "updateGrammar" 'off)))
          (should (equal (car (voxmacs-test--fields sent "updateGrammar" 'off)) ["wiggle gadget"]))
          (let ((grammars (funcall sent "setGrammar")))
            (voxmacs-test-warm-mode 1)
            (voxmacs--after-command)
            (voxmacs-test--wait (lambda () (cdr (voxmacs-test--fields sent "updateGrammar" 'off))))
            (should (equal (cadr (voxmacs-test--fields sent "updateGrammar" 'off)) []))
            (should (equal (funcall sent "setGrammar") grammars)))))
    (phony-remove-rule 'voxmacs-test-snake)
    (voxmacs-grammar-set-user-commands nil)))

(ert-deftest voxmacs-bridge-explains-a-rejection-when-asked ()
  (let ((voxmacs-explain-rejections t))
    (voxmacs-test-with-helper (list '((replies . ((parse . ((commands)
                                                           (closest . ((id . "call") (grammar . "awake")
                                                                       (matched . 2) (unfitted . "jones"))))))))
                                    voxmacs-test--listening
                                    '((emit . ((method . "rejected") (params . ((text . "call alice jones now")))))))
      (with-current-buffer (get-buffer-create "*voxmacs-log*") (erase-buffer))
      (voxmacs-test--wait (lambda () (string-search "jones\" did not fit"
                                                    (with-current-buffer "*voxmacs-log*" (buffer-string)))))
      (should (equal (alist-get 'text (car (funcall sent "parse"))) "call alice jones now")))))

(ert-deftest voxmacs-bridge-explains-no-rejection-while-a-password-is-read ()
  (let ((voxmacs-explain-rejections t))
    (voxmacs-test-with-helper (list voxmacs-test--listening)
      (voxmacs-test--wait (lambda () (eq (voxmacs-status) 'awake)))
      (with-current-buffer (get-buffer-create "*voxmacs-log*") (erase-buffer))
      (let ((voxmacs--sensitive t))
        (voxmacs--notification voxmacs--connection "rejected" '((text . "hunter two"))))
      (should-not (string-match-p "hunter" (with-current-buffer "*voxmacs-log*" (buffer-string)))))))

(ert-deftest voxmacs-bridge-reports-its-focus ()
  (voxmacs-test-with-helper (list voxmacs-test--listening '((wait_for . "set:focused")))
    (voxmacs-test--wait (lambda () (voxmacs-test--fields sent "set" 'focused)))
    (should (memq (car (voxmacs-test--fields sent "set" 'focused)) '(t nil)))))

(ert-deftest voxmacs-bridge-takes-focus-back-beside-a-terminal-frame ()
  ;; A terminal frame cannot tell its focus; a graphical one beside it
  ;; has focus, loses it to another program, then gets it back.
  (voxmacs-test-with-helper (list voxmacs-test--listening '((wait_for . "set:focused")))
    (voxmacs-test--wait (lambda () (voxmacs-test--fields sent "set" 'focused)))
    (let ((before (length (voxmacs-test--fields sent "set" 'focused)))
          (graphical nil))
      (cl-letf (((symbol-function 'frame-list) (lambda () '(tty gui)))
                ((symbol-function 'frame-focus-state) (lambda (f) (if (eq f 'tty) 'unknown graphical))))
        (dolist (state '(t nil t))
          (setq graphical state)
          (voxmacs--send-focus)))
      (ignore-errors (voxmacs-test--wait (lambda () (>= (length (voxmacs-test--fields sent "set" 'focused)) (+ before 3))) 1))
      (should (equal (nthcdr before (voxmacs-test--fields sent "set" 'focused))
                     '(t nil t))))))

(ert-deftest voxmacs-bridge-refuses-a-grammar-it-never-sent ()
  (voxmacs-test-with-helper (list voxmacs-test--listening
                                  `((phrase . ((text . "chuck blue bomb")
                                               (commands . [((words . "chuck blue bomb")
                                                             (command . ((grammar . "planted"))))])))))
    (voxmacs-test--wait (lambda () (voxmacs-test--answers received)))
    (should (string-match-p "planted" (nth 2 (car (voxmacs-test--answers received)))))
    (should (equal (buffer-string) "alpha beta gamma
"))
    (should (string-match-p "never sent" (with-current-buffer "*voxmacs-log*" (buffer-string))))))

(ert-deftest voxmacs-bridge-keeps-a-password-out-of-its-log ()
  (voxmacs-test-with-helper (list voxmacs-test--listening '((wait_for . "set:sensitive"))
                                  '((phrase . ((text . "say hunter two") (commands . []))))
                                  '((wait_for . "set:sensitive") (count . 2)))
    (voxmacs-test--wait (lambda () (eq (voxmacs-status) 'awake)))
    (with-current-buffer (get-buffer-create "*voxmacs-log*") (erase-buffer))
    (let ((read-passwd-mode t)) (voxmacs--send-sensitive))
    (voxmacs-test--wait (lambda () (voxmacs-test--answers received)))
    (let ((read-passwd-mode nil)) (voxmacs--send-sensitive))
    (voxmacs-test--wait (lambda () (= 2 (length (voxmacs-test--fields sent "set" 'sensitive)))))
    (should (equal (voxmacs-test--fields sent "set" 'sensitive) '(t nil)))
    (should-not (string-match-p "hunter" (with-current-buffer "*voxmacs-log*" (buffer-string))))))

(ert-deftest voxmacs-bridge-says-when-incant-has-not-approved-it ()
  (let ((messages nil))
    (cl-letf (((symbol-function 'message)
               (lambda (fmt &rest args) (push (apply #'format fmt args) messages))))
      (voxmacs-test-with-helper (list '((initialize . ((state . ((approved . :false))))))
                                      voxmacs-test--listening)
        (voxmacs-test--wait (lambda () (seq-find (lambda (m) (string-match-p "incant allow" m)) messages)))))))

(ert-deftest voxmacs-bridge-sends-its-vocabulary-again-once-approved ()
  (voxmacs-test-with-helper (list '((initialize . ((state . ((approved . :false))))))
                                  '((refuse_once . ((setBase . -32603))))
                                  voxmacs-test--listening '((sleep . 0.3))
                                  '((emit . ((method . "state")
                                             (params . ((approved . t) (owner . t)
                                                        (changed . "approval")))))))
    (voxmacs-test--wait (lambda () (= 2 (length (funcall sent "setBase")))))
    (voxmacs-test--wait (lambda () (= 2 (length (funcall sent "setContext")))))))

(ert-deftest voxmacs-bridge-runs-phrases-of-a-grammar-sent-before-a-refusal ()
  (voxmacs-test-with-helper (list '((refuse_once . ((setContext . -32603))))
                                  voxmacs-test--listening '((sleep . 0.2))
                                  `((phrase . ((text . "chuck blue bomb")
                                               (commands . [((words . "chuck blue bomb")
                                                             (command . ((grammar . "awake"))))])))))
    (with-current-buffer (get-buffer-create "*voxmacs-log*") (erase-buffer))
    (voxmacs-test--wait (lambda () (voxmacs-test--answers received)))
    (should-not (string-match-p "sent no grammar" (or (nth 2 (car (voxmacs-test--answers received))) "")))
    (should-not (string-match-p "never sent" (with-current-buffer "*voxmacs-log*" (buffer-string))))))

(ert-deftest voxmacs-bridge-keeps-a-password-out-of-its-log-however-jsonrpc-gives-it ()
  (voxmacs-test-with-helper (list voxmacs-test--listening)
    (voxmacs-test--wait (lambda () (eq (voxmacs-status) 'awake)))
    (with-current-buffer (get-buffer-create "*voxmacs-log*") (erase-buffer))
    (let ((voxmacs--sensitive t))
      (string-match "x\\(y\\)" "xy")
      (jsonrpc-convert-from-endpoint voxmacs--connection
                                     '(:jsonrpc "2.0" :method "partial" :params (:text "say hunter two")))
      (should (equal (match-string 1 "xy") "y")))
    (should-not (string-match-p "hunter" (with-current-buffer "*voxmacs-log*" (buffer-string))))))

(ert-deftest voxmacs-bridge-refuses-the-daemon-where-incant-has-none ()
  (let ((voxmacs-helper-transport 'daemon)
        (system-type 'berkeley-unix))
    (should-error (voxmacs--start) :type 'user-error)
    (should-not (voxmacs-running-p))))

(ert-deftest voxmacs-bridge-says-incant-does-not-run-on-windows ()
  (let ((voxmacs-helper-transport 'stdio)
        (system-type 'windows-nt))
    (should (string-match-p "Windows" (cadr (should-error (voxmacs--start) :type 'user-error))))
    (should-not (voxmacs-running-p))))

(ert-deftest voxmacs-bridge-on-macos-needs-the-incant-inside-the-app ()
  (let* ((dir (make-temp-file "voxmacs-helper" t))
         (voxmacs-helper-program (expand-file-name "incant" dir))
         (voxmacs-helper-transport 'daemon)
         (system-type 'darwin))
    (unwind-protect
        (progn
          (write-region "" nil voxmacs-helper-program)
          (set-file-modes voxmacs-helper-program #o755)
          (should (string-match-p "Incant\\.app"
                                  (cadr (should-error (voxmacs--start) :type 'user-error))))
          (should-not (voxmacs-running-p)))
      (delete-directory dir t))))

(ert-deftest voxmacs-bridge-listens-once-a-late-reply-comes ()
  "As after a first start's model download."
  (let ((jsonrpc-default-request-timeout 0.5))
    (voxmacs-test-with-helper (list '((delay . ((setContext . 1.5)))) voxmacs-test--listening)
      (voxmacs-test--wait (lambda () voxmacs--listening))
      (should voxmacs--listening))))

(ert-deftest voxmacs-bridge-answers-a-ping ()
  (voxmacs-test-with-helper (list voxmacs-test--listening
                                  '((emit . ((id . 99) (method . "ping")))))
    (voxmacs-test--wait (lambda () (seq-find (lambda (m) (equal (alist-get 'id m) 99)) (funcall received))))
    (let ((reply (seq-find (lambda (m) (equal (alist-get 'id m) 99)) (funcall received))))
      (should (alist-get 'result reply))
      (should-not (alist-get 'error reply)))))

(ert-deftest voxmacs-bridge-tells-how-to-take-speech-back ()
  (let ((messages nil))
    (cl-letf (((symbol-function 'message)
               (lambda (fmt &rest args) (push (apply #'format fmt args) messages))))
      (voxmacs-test-with-helper (list voxmacs-test--listening
                                      '((emit . ((method . "state")
                                                 (params . ((approved . t) (owner . :false)
                                                            (changed . ["owner"])))))))
        (voxmacs-test--wait (lambda () (seq-find (lambda (m) (string-match-p "took over" m)) messages)))
        (should (string-match-p "voxmacs-off.*voxmacs-on"
                                (seq-find (lambda (m) (string-match-p "took over" m)) messages)))))))

(ert-deftest voxmacs-bridge-quitting-emacs-removes-hats-then-shuts-the-helper-down ()
  (let ((voxmacs-helper-transport 'stdio))
    (voxmacs-test-with-helper (list voxmacs-test--listening)
      (voxmacs-test--wait (lambda () (eq (voxmacs-status) 'awake)))
      (voxmacs-mode 1)
      (let (hats-at-shutdown)
        (cl-letf* ((request (symbol-function 'jsonrpc-async-request))
                   ((symbol-function 'jsonrpc-async-request)
                    (lambda (conn method &rest args)
                      (when (equal method "shutdown")
                        (setq hats-at-shutdown (list global-hatty-mode)))
                      (apply request conn method args))))
          (unwind-protect (run-hooks 'kill-emacs-hook)
            (voxmacs-mode -1)))
        (should (equal hats-at-shutdown '(nil))))
      (should (eq (voxmacs-status) 'off))
      (should (equal (alist-get 'method (car (last (funcall received)))) "shutdown")))))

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

(ert-deftest voxmacs-record-session-keeps-the-running-mode ()
  (let* ((voxmacs-record-directory (make-temp-file "voxmacs-rec" t))
         (file (make-temp-file "voxmacs-scenario" nil ".json" "[]"))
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
         (scenario (list '((wait_for . "record")) (voxmacs-test--phrase "chuck blue bomb")))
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
            (voxmacs-test--wait (lambda () (= 2 (length (seq-filter (lambda (m) (equal (alist-get 'method m) "record"))
                                                                     (voxmacs-test--received file))))))
            (should (equal (mapcar (lambda (m) (alist-get 'path (alist-get 'params m)))
                                   (seq-filter (lambda (m) (equal (alist-get 'method m) "record"))
                                               (voxmacs-test--received file)))
                           (list (expand-file-name "audio.wav" dir) "")))
            (should (equal (with-temp-buffer (insert-file-contents (expand-file-name "before.txt" dir)) (buffer-string))
                           "alpha beta gamma\n"))
            (should (equal (with-temp-buffer (insert-file-contents (expand-file-name "after.txt" dir)) (buffer-string))
                           "alpha gamma\n"))
            (should (string-match-p "chuck blue bomb"
                                    (with-temp-buffer (insert-file-contents (expand-file-name "events.jsonl" dir)) (buffer-string))))
            (should (length= (with-temp-buffer (insert-file-contents (expand-file-name "hats.json" dir))
                                               (json-parse-buffer))
                             3))))
      (voxmacs--stop)
      (delete-directory voxmacs-record-directory t))))

;;;; Log

(defun voxmacs-test--log ()
  (with-current-buffer (get-buffer-create "*voxmacs-log*") (buffer-string)))

(defmacro voxmacs-test-with-fresh-log (&rest body)
  `(progn (when (get-buffer "*voxmacs-log*") (kill-buffer "*voxmacs-log*"))
          ,@body))

(ert-deftest voxmacs-log-summarizes-grammars ()
  (voxmacs-test-with-fresh-log
   (voxmacs-test-with-helper (list voxmacs-test--listening)
     (voxmacs-test--wait (lambda () (eq (voxmacs-status) 'awake)))
     (let ((line (seq-find (lambda (l) (string-search "setGrammar" l))
                           (split-string (voxmacs-test--log) "\n"))))
       (should (string-match-p "setGrammar awake (grammar)" line))
       (should-not (string-search "<emacs>" line))))))

(ert-deftest voxmacs-log-keeps-the-helper-stderr ()
  (voxmacs-test-with-fresh-log
   (voxmacs-test-with-helper (list '((stderr . "model failed to load")) '((exit . 1)))
     ;; stderr is its own pipe, so it can be read after the exit.
     (voxmacs-test--wait (lambda () (and (not (voxmacs-running-p))
                                         (string-search "model failed to load" (voxmacs-test--log))))))))

(ert-deftest voxmacs-log-drops-the-oldest-lines ()
  (voxmacs-test-with-fresh-log
   (let ((voxmacs-log-max-size 2000))
     (voxmacs-test-with-helper
         (append (mapcar (lambda (i) `((stderr . ,(format "line %03d %s" i (make-string 40 ?x)))))
                         (number-sequence 1 200))
                 '(((exit . 0))))
       (voxmacs-test--wait (lambda () (string-search "line 200" (voxmacs-test--log))))
       (let ((log (voxmacs-test--log)))
         (should (<= (length log) 2000))
         (should-not (string-search "line 001" log))
         (should (string-match-p "\\`[0-9:.]+ " log)))))))

(ert-deftest voxmacs-bridge-switches-the-vocabulary-with-the-speech-mode ()
  (voxmacs-test-with-helper (list '((initialize . ((capabilities . ((dictation . t))))))
                                  voxmacs-test--listening
                                  (voxmacs-test--phrase "dictation mode") '((wait_for . "setContext") (count . 2))
                                  (voxmacs-test--phrase "see you") (voxmacs-test--phrase "command mode")
                                  '((wait_for . "setContext") (count . 3)) (voxmacs-test--phrase "hello again"))
    (goto-char (point-max))
    (voxmacs-test--wait (lambda () (= 4 (length (voxmacs-test--answers received)))))
    (should (equal (voxmacs-test--contexts sent) '("awake" "dictation" "awake")))
    ;; Each grammar is sent once, and listened with again by name.
    (should (equal (mapcar (lambda (p) (alist-get 'name p)) (funcall sent "setGrammar")) '("awake" "dictation")))
    (should (equal (buffer-string) "alpha beta gamma\nsee you"))))

(ert-deftest voxmacs-bridge-switches-the-vocabulary-when-a-command-changes-the-mode ()
  (voxmacs-test-with-helper (list voxmacs-test--listening)
    (voxmacs-test--wait (lambda () (eq (voxmacs-status) 'awake)))
    (let ((overriding-terminal-local-map (define-keymap "<voxmacs-test-elisp>" #'emacs-lisp-mode)))
      (execute-kbd-macro [voxmacs-test-elisp]))
    (voxmacs-test--wait (lambda () (= 2 (length (funcall sent "setContext")))))
    (should (equal (voxmacs-test--contexts sent) '("awake" "code")))))

(ert-deftest voxmacs-bridge-sends-the-vocabulary-a-command-changed-before-its-answer ()
  "The helper hears speech after a phrase once it is answered."
  (voxmacs-define-commands 'voxmacs-test '(("lisp now" emacs-lisp-mode)))
  (unwind-protect
      (voxmacs-test-with-helper (list voxmacs-test--listening (voxmacs-test--phrase "lisp now"))
        (voxmacs-test--wait (lambda () (voxmacs-test--answers received)))
        (let* ((messages (funcall received))
               (context (seq-position messages "code" (lambda (m code)
                                                      (equal (alist-get 'grammars (alist-get 'params m)) (vector code)))))
               (answer (seq-position messages nil (lambda (m _) (and (alist-get 'id m) (not (alist-get 'method m)))))))
          (should (eq major-mode 'emacs-lisp-mode))
          (should (and context answer (< context answer)))))
    (voxmacs-define-commands 'voxmacs-test nil)))

(ert-deftest voxmacs-bridge-sends-a-modules-templates-while-it-is-enabled ()
  (phony-define-module voxmacs-test-module)
  (unwind-protect
      (progn
        (eval '(voxmacs-template awake ("zork frob") :module voxmacs-test-module) t)
        (voxmacs-test-with-helper (list voxmacs-test--listening)
          (voxmacs-test--wait (lambda () (eq (voxmacs-status) 'awake)))
          (let ((templates (lambda ()
                             (voxmacs-test--settle)
                             (mapcar (lambda (p)
                                       (seq-some (lambda (tm) (equal (alist-get 'id tm) "{zork frob}"))
                                                 (alist-get 'templates (alist-get 'grammar p))))
                                     (funcall sent "setGrammar"))))
                (inhibit-message t))
            (should (equal (funcall templates) '(nil)))
            (phony-enable-module 'voxmacs-test-module)
            (voxmacs--send-vocabulary)
            (should (equal (funcall templates) '(nil t)))
            (phony-disable-module 'voxmacs-test-module)
            (voxmacs--send-vocabulary)
            (should (equal (funcall templates) '(nil t nil))))))
    (let ((inhibit-message t)) (phony-disable-module 'voxmacs-test-module))
    (phony-remove-rule 'voxmacs-awake/zork-frob)
    (phony-remove-rule 'voxmacs-literal/zork-frob)))

(ert-deftest voxmacs-bridge-sends-the-vocabulary-once-when-ready ()
  "Even when a slot's words change as the helper starts."
  (let ((voxmacs--slot-providers (cons (cons "voxmacs-test-slot" (lambda () '("frob"))) voxmacs--slot-providers)))
    (unwind-protect
        (voxmacs-test-with-helper (list voxmacs-test--listening)
          (voxmacs-test--wait (lambda () (eq (voxmacs-status) 'awake)))
          (voxmacs-test--settle)
          (should (= 1 (length (funcall sent "setGrammar"))))
          (should-not (voxmacs-test--fields sent "updateGrammar" 'lists)))
      (voxmacs-grammar-unset-runtime-slots '("voxmacs-test-slot")))))

(ert-deftest voxmacs-bridge-refuses-dictation-without-the-model ()
  (voxmacs-test-with-helper (list voxmacs-test--listening (voxmacs-test--phrase "dictation mode"))
    (voxmacs-test--wait (lambda () (voxmacs-test--answers received)))
    (should (eq voxmacs-speech-mode 'command))
    (should (equal (voxmacs-test--contexts sent) '("awake")))
    (should (nth 2 (car (voxmacs-test--answers received))))))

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

(ert-deftest voxmacs-mode-runs-without-a-command-set-or-the-editing-packages ()
  (let* ((editing '("hatty" "cursorfree" "multiple-cursors"))
         (dirs (seq-remove (lambda (dir) (seq-some (lambda (p) (string-search p dir)) editing)) load-path))
         (check (format "(progn (require 'voxmacs-mode)
                         (setq voxmacs-parse-program %S)
                         (defvar voxmacs-test-said nil)
                         (phony-defun voxmacs-test-hello \"hello there\" :interactive t (setq voxmacs-test-said t))
                         (voxmacs-mode 1)
                         (voxmacs-run-command \"hello there\")
                         (prin1 (list voxmacs-mode phony-recognition-engine (featurep 'tome) voxmacs-test-said))
                         (voxmacs-mode -1)
                         (prin1 (list voxmacs-mode phony-recognition-engine)))"
                        voxmacs-parse-program))
         (out (with-output-to-string
                (apply #'call-process (expand-file-name invocation-name invocation-directory) nil standard-output nil
                       "-Q" "-batch" (append (mapcan (lambda (dir) (list "-L" dir)) dirs)
                                             (list "--eval" check))))))
    (should (string-suffix-p "(t voxmacs nil t)(nil nil)" (string-trim out)))))

(ert-deftest voxmacs-every-file-loads-on-its-own ()
  (dolist (file (directory-files (file-name-directory (locate-library "voxmacs")) nil "\\`[a-z].*\\.el\\'"))
    (let ((status (apply #'call-process (expand-file-name invocation-name invocation-directory) nil nil nil
                         "-Q" "-batch" (append (mapcan (lambda (dir) (list "-L" dir)) load-path)
                                               (list "-l" (file-name-sans-extension file))))))
      (should (equal (cons file status) (cons file 0))))))
