;;; voxmacs-process.el --- Speech helper process -*- lexical-binding: t -*-

;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:

;; Runs the voiced helper and speaks its JSON-lines protocol.  Recognized
;; phrases go to `voxmacs-execute'; state changes switch the helper's
;; vocabulary.

;;; Code:

(require 'cl-lib)
(require 'json)
(require 'voxmacs-grammar)
(require 'voxmacs-actions)

(defconst voxmacs-protocol-version 2)

(defconst voxmacs--root
  (expand-file-name ".." (file-name-directory (or load-file-name buffer-file-name))))

(defcustom voxmacs-helper-program
  (let ((dev (expand-file-name "dist/voiced" voxmacs--root)))
    (if (file-exists-p dev) dev (locate-user-emacs-file "voxmacs-helper/voiced")))
  "Path to the voiced helper: a development build in dist/, otherwise a
release archive unpacked into `user-emacs-directory'."
  :type 'file
  :group 'voxmacs)

(defcustom voxmacs-helper-args nil
  "Extra arguments for the helper, such as (\"-mode\" \"kws\")."
  :type '(repeat string)
  :group 'voxmacs)

(defcustom voxmacs-normalize-microphone t
  "Non-nil to bring a quiet or clipping microphone's speech to a normal level.
The recognizer gets wrong words from speech under about -30 dBFS or
over -10; this changes nothing for speech between.  Setting it with
`setopt' restarts a running helper, unless it is recording a session."
  :type 'boolean
  :set (lambda (sym val)
         (let ((changed (and (boundp sym) (not (eq (symbol-value sym) val)))))
           (set-default sym val)
           (when (and changed (fboundp 'voxmacs-running-p) (voxmacs-running-p))
             (if (bound-and-true-p voxmacs--recording)
                 (message "voxmacs: the microphone setting applies when the recording stops")
               (voxmacs--restart)))))
  :group 'voxmacs)

(defcustom voxmacs-start-timeout 30
  "Seconds to wait for the helper to report its vocabulary set."
  :type 'number
  :group 'voxmacs)

(defcustom voxmacs-log-max-size 1000000
  "Characters kept in *voxmacs-log*; the oldest lines go first."
  :type 'natnum
  :group 'voxmacs)

(defcustom voxmacs-macos-check t
  "Non-nil to check on macOS that this Emacs can be granted the microphone."
  :type 'boolean
  :group 'voxmacs)

(defvar voxmacs--process nil)
(defvar voxmacs--seq 0 "Seq of the last vocabulary sent; results with any other seq are dropped.")
(defvar voxmacs--sent-vocabulary nil
  "The `voxmacs-grammar-protocol-key' of the vocabulary last sent.")
(defvar voxmacs--sent-base nil
  "The base change last sent, as `voxmacs-grammar-base-change' gives it.")
(defvar voxmacs--listening nil "Non-nil once the helper confirmed the first vocabulary.")
(defvar voxmacs-event-functions nil
  "Functions called with each message from the helper, as an alist.")

(defun voxmacs--log (fmt &rest args)
  (with-current-buffer (get-buffer-create "*voxmacs-log*")
    (goto-char (point-max))
    (insert (format-time-string "%T.%3N ") (apply #'format fmt args) "\n")
    (when (> (buffer-size) voxmacs-log-max-size)
      (save-excursion
        (goto-char (- (point-max) voxmacs-log-max-size))
        (forward-line 1)
        (delete-region (point-min) (point))))))

(defun voxmacs--lines (proc chunk fn)
  "Call FN on each whole line PROC has sent, CHUNK being its newest output."
  (let ((pending (concat (process-get proc 'pending) chunk))
        (start 0)
        end)
    (while (setq end (string-search "\n" pending start))
      (funcall fn (substring pending start end))
      (setq start (1+ end)))
    (process-put proc 'pending (substring pending start))))

(defun voxmacs-running-p ()
  (and voxmacs--process (process-live-p voxmacs--process)))

(defun voxmacs-status ()
  "One of `off', `starting', `asleep' or `awake'."
  (cond ((not (voxmacs-running-p)) 'off)
        ((not voxmacs--listening) 'starting)
        (t voxmacs-state)))

;;;; Sending

(defun voxmacs--send (msg)
  (when (voxmacs-running-p)
    (let ((line (json-serialize msg)))
      (voxmacs--log "-> %s" (if (assq 'grammar msg)
                                (format "%s (grammar: %d bytes)"
                                        (json-serialize (assq-delete-all 'grammar (copy-alist msg)))
                                        (string-bytes line))
                              line))
      (condition-case err
          (process-send-string voxmacs--process (concat line "\n"))
        (error (voxmacs--log "send failed: %s" (error-message-string err)))))))

(defun voxmacs--send-vocabulary (&optional force)
  (let ((seq voxmacs--seq))
    (voxmacs--update-slots)
    ;; A slot that changed sent the vocabulary already.
    (when (/= seq voxmacs--seq) (setq force nil)))
  (let ((base (voxmacs-grammar-base-change)))
    (unless (equal base voxmacs--sent-base)
      (setq voxmacs--sent-base base force t)
      (voxmacs--send `((type . "set_base") (base . ,(or base (make-hash-table)))))))
  (let* ((vocab (voxmacs-listening-vocabulary))
         (key (voxmacs-grammar-protocol-key vocab)))
    (when (or force (and (not (equal key voxmacs--sent-vocabulary))
                         ;; A chain is heard with one vocabulary.
                         (not (voxmacs--chain-waiting-p))))
      (setq voxmacs--seq (1+ voxmacs--seq)
            voxmacs--sent-vocabulary key)
      (voxmacs--send `((type . "set_vocabulary")
                       (seq . ,voxmacs--seq)
                       (name . ,(symbol-name vocab))
                       (grammar . ,(voxmacs-grammar-protocol-vocabulary vocab)))))))

(defcustom voxmacs-warm-count 3
  "How many recognizers the helper builds ahead, while Emacs is idle, for
the vocabulary heard once the mode of a family or of a table of
`voxmacs-define-commands' turns on, so the first command after it is
heard at once.  Each costs memory and a build of 0.4 to 1 s."
  :type 'natnum
  :group 'voxmacs)

(defvar voxmacs--warm-timer nil)

(defvar voxmacs--warmed nil
  "(VOCABULARY TICK TABLES) of the last warming, so each is done once.")

(defun voxmacs--warm ()
  "Have the helper build, without switching to them, the vocabularies heard
when one more conditional table's mode turns on, up to
`voxmacs-warm-count' for the vocabulary listened with now.  The idle
timer `voxmacs--start' sets runs it."
  (if (not (voxmacs-running-p))
      (when (timerp voxmacs--warm-timer)
        (cancel-timer voxmacs--warm-timer)
        (setq voxmacs--warm-timer nil))
    (when voxmacs--listening
      (with-current-buffer (window-buffer (selected-window))
        (let* ((vocab (voxmacs-listening-vocabulary))
               (candidates (take voxmacs-warm-count (voxmacs--warm-candidates)))
               (key (list vocab voxmacs-grammar--runtime-tick (mapcar #'car candidates))))
          (unless (equal voxmacs--warmed key)
            (setq voxmacs--warmed key)
            (dolist (candidate candidates)
              (voxmacs--warm-one vocab candidate))))))))

(defun voxmacs--warm-candidates ()
  "The conditional tables not heard here, as (TABLE . FAMILY): FAMILY is
the entry of `voxmacs--families' of a family not read yet."
  (append
   (cl-loop for (table . condition) in (append voxmacs--command-conditions voxmacs--action-conditions)
            when (and (alist-get table voxmacs--tables) (not (voxmacs--holds-p condition)))
            collect (list table))
   (cl-loop for family in voxmacs--families
            for source = (nth 3 family)
            when (and (not (voxmacs--holds-p (car family)))
                      (or (eq source t) (consp source) (boundp source)))
            collect (cons (car family) family))))

(defun voxmacs--warm-one (vocab candidate)
  "Have the helper build VOCAB as heard once CANDIDATE's table turns on.
A family not read yet is read without registering it."
  (pcase-let* ((`(,table . ,family) candidate)
               (rows (voxmacs--conditional-words (lambda (tb c) (or (eq tb table) (voxmacs--holds-p c)))))
               (commands (assq 'commands rows)))
    (when family
      (setcdr commands (sort (append (mapcar #'car (voxmacs--family-rows family)) (cdr commands)) #'string<)))
    (let ((voxmacs-grammar--runtime-slots (append (voxmacs--row-slot-words rows) voxmacs-grammar--runtime-slots)))
      (voxmacs--send `((type . "warm_vocabulary")
                       (seq . ,voxmacs--seq)
                       (name . ,(symbol-name vocab))
                       (grammar . ,(voxmacs-grammar-protocol-vocabulary vocab)))))))

(defun voxmacs--on-state-change (_state)
  (when (voxmacs-running-p) (voxmacs--send-vocabulary)))

(defun voxmacs--on-grammar-change ()
  (when (voxmacs-running-p) (voxmacs--send-vocabulary)))

(add-hook 'voxmacs-grammar-change-hook #'voxmacs--on-grammar-change)

(defun voxmacs--after-command ()
  "Send the vocabulary if the command changed it: another buffer or window,
a major or minor mode, a parser, a forced language."
  (when (voxmacs-running-p) (voxmacs--send-vocabulary)))

;;;; Receiving

(defun voxmacs--filter (proc chunk)
  (voxmacs--lines proc chunk #'voxmacs--handle-line))

(defun voxmacs--stderr-filter (proc chunk)
  (voxmacs--lines proc chunk (lambda (line) (voxmacs--log "stderr %s" line))))

(defun voxmacs--handle-line (line)
  (voxmacs--log "<- %s" line)
  (let ((msg (condition-case nil
                 (json-parse-string line :object-type 'alist :null-object nil)
               (json-parse-error nil))))
    (when msg
      (run-hook-with-args 'voxmacs-event-functions msg)
      (let-alist msg
        (pcase .type
          ("hello"
           (setq voxmacs-dictation-available (eq .dictation t))
           (unless (equal .protocol voxmacs-protocol-version)
             (message "voxmacs: helper speaks protocol %s, this Emacs package needs %s; stopping it"
                      .protocol voxmacs-protocol-version)
             (voxmacs--stop t)))
          ("ready" (voxmacs--send-vocabulary t))
          ("vocabulary_set"
           (when (and (eql .seq voxmacs--seq) (not voxmacs--listening))
             (setq voxmacs--listening t)
             (message "voxmacs: listening")
             (force-mode-line-update t)))
          ("phrase"
           (when (eql .seq voxmacs--seq)
             (voxmacs-execute .text (voxmacs-parse-lists .commands))))
          ("audio_level" (voxmacs--report-level msg))
          ("error"
           (message "voxmacs: helper error %s: %s" .code .message)))))))

;;;; Microphone level

(defvar voxmacs--level-requested nil
  "The seq of the check `voxmacs-check-microphone' waits for, or nil.")

(defvar voxmacs--level-seq 0)

(defvar voxmacs--level-timeout 15
  "Seconds `voxmacs-check-microphone' waits for its report.")

(defconst voxmacs--level-advice
  '(("clipping" . "it clips: lower the input volume")
    ("quiet" . "speech is quiet: raise the input volume or move closer")
    ("noisy" . "the background is loud next to speech: move closer or use another microphone")
    ("no_speech" . "it heard no speech")))

(defun voxmacs-check-microphone ()
  "Measure the microphone over the next five seconds, while you speak.
The helper also measures its first five seconds when it starts, and
reports only problems then."
  (interactive)
  (unless (voxmacs-running-p) (user-error "voxmacs is off"))
  (let ((seq (setq voxmacs--level-seq (1+ voxmacs--level-seq))))
    (setq voxmacs--level-requested seq)
    (voxmacs--send `((type . "check_audio") (seq . ,seq)))
    (run-at-time voxmacs--level-timeout nil
                 (lambda ()
                   (when (eql voxmacs--level-requested seq)
                     (setq voxmacs--level-requested nil)
                     (message "voxmacs: the microphone check got too little audio; see *voxmacs-log*")))))
  (message "voxmacs: measuring the microphone; say something for five seconds"))

(defun voxmacs--report-level (msg)
  (let-alist msg
    (let* ((requested (and .seq (eql .seq voxmacs--level-requested)))
           (problems (if requested
                         (append .level.problems nil)
                       (remove "no_speech" (append .level.problems nil))))
           (advice (mapconcat (lambda (p) (alist-get p voxmacs--level-advice p nil #'equal))
                              problems "; ")))
      (cond (requested
             (setq voxmacs--level-requested nil)
             (message "voxmacs: microphone speech %s dBFS, noise %s dBFS: %s"
                      .level.speech_db .level.noise_db (if problems advice "fine")))
            (problems
             (message "voxmacs: microphone: %s (M-x voxmacs-check-microphone measures again)"
                      advice))))))

(defun voxmacs--sentinel (proc event)
  (voxmacs--log "process %s" (string-trim event))
  (unless (process-live-p proc)
    (when (and (eq proc voxmacs--process) (not (process-get proc 'stopping)))
      (if (and (eq (process-status proc) 'signal) (eql (process-exit-status proc) 6)
               (voxmacs--app-lacks-mic-key-p))
          (message "%s; see *voxmacs-log*" voxmacs--missing-key-message)
        (message "voxmacs: helper exited unexpectedly (%s); see *voxmacs-log*" (string-trim event))))
    (when (eq proc voxmacs--process)
      (setq voxmacs--process nil voxmacs--listening nil voxmacs--sent-vocabulary nil
            voxmacs--sent-base nil voxmacs--level-requested nil voxmacs-dictation-available t))
    (force-mode-line-update t)))

;;;; macOS microphone permission

;; macOS grants the microphone to the app responsible for the helper:
;; GUI Emacs, or the terminal running Emacs.  An app whose Info.plist lacks
;; the usage key gets the helper killed with SIGABRT, without a prompt.

(defconst voxmacs--mic-key "NSMicrophoneUsageDescription")

(defconst voxmacs--missing-key-message
  "voxmacs: this Emacs.app cannot ask for the microphone: its Info.plist \
lacks NSMicrophoneUsageDescription.  Use emacs-plus, or Emacs in a terminal; \
see the README's macOS section")

(defun voxmacs--app-info-plist ()
  "The Info.plist of the app bundle Emacs runs from, or nil."
  (let ((dir (directory-file-name invocation-directory)))
    (while (and dir (not (string-suffix-p ".app" dir)))
      (let ((up (directory-file-name (file-name-directory dir))))
        (setq dir (unless (equal up dir) up))))
    (when dir (expand-file-name "Contents/Info.plist" dir))))

(defun voxmacs--plist-has-mic-key (file)
  ;; A binary plist stores its keys as plain ASCII too.
  (with-temp-buffer
    (set-buffer-multibyte nil)
    (insert-file-contents-literally file)
    (search-forward voxmacs--mic-key nil t)))

(defun voxmacs--app-lacks-mic-key-p ()
  "Non-nil in GUI Emacs on macOS whose Info.plist lacks the microphone key."
  (and (eq system-type 'darwin) (not (daemonp)) initial-window-system
       (let ((plist (voxmacs--app-info-plist)))
         (and plist (file-readable-p plist) (not (voxmacs--plist-has-mic-key plist))))))

(defun voxmacs--macos-check ()
  "Refuse to start where macOS cannot grant the helper the microphone."
  (when (and (eq system-type 'darwin) voxmacs-macos-check)
    (cond
     ((and (daemonp) (not (getenv "TERM")))
      (user-error "voxmacs: an Emacs daemon started by launchd has no app to hold \
the microphone permission; start the daemon from a terminal, or use GUI Emacs \
(set `voxmacs-macos-check' to nil to try anyway)"))
     ((voxmacs--app-lacks-mic-key-p)
      (user-error "%s (set `voxmacs-macos-check' to nil to try anyway)"
                  voxmacs--missing-key-message))
     ((and (not (daemonp)) initial-window-system))
     (t
      (message "voxmacs: macOS will ask to give the microphone to your terminal, \
which lets every program run from it record")))))

;;;; Commands

(defun voxmacs--start ()
  (unless (file-executable-p voxmacs-helper-program)
    (user-error "voxmacs: helper not found at %s; M-x voxmacs-install-helper downloads it"
                voxmacs-helper-program))
  (voxmacs--macos-check)
  (voxmacs-commands-ensure)
  (setq voxmacs--listening nil voxmacs--sent-vocabulary nil voxmacs--sent-base nil voxmacs--warmed nil)
  (voxmacs-set-state 'awake)
  (unless (timerp voxmacs--warm-timer)
    (setq voxmacs--warm-timer (run-with-idle-timer 2 t #'voxmacs--warm)))
  (setq voxmacs--process
        (make-process :name "voiced"
                      :command `(,voxmacs-helper-program
                                 ;; Older helpers lack the flag; pass it only when needed.
                                 ,@(unless voxmacs-normalize-microphone '("-front-end" "none"))
                                 ,@voxmacs-helper-args)
                      :connection-type 'pipe
                      :coding 'utf-8
                      :noquery t
                      :stderr (make-pipe-process :name "voiced-stderr"
                                                 :noquery t
                                                 :filter #'voxmacs--stderr-filter)
                      :filter #'voxmacs--filter
                      :sentinel #'voxmacs--sentinel)))

(defun voxmacs--restart ()
  "Restart the helper, keeping the sleep state."
  (let ((state voxmacs-state))
    (voxmacs--stop)
    (voxmacs--start)
    (voxmacs-set-state state)))

(defun voxmacs--stop (&optional no-wait)
  "Ask the helper to shut down, killing it if it is still alive after 2 s.
With NO-WAIT, as from inside the process filter, return at once."
  (when (voxmacs-running-p)
    (let ((proc voxmacs--process))
      (process-put proc 'stopping t)
      (voxmacs--send '((type . "shutdown")))
      (if no-wait
          (run-at-time 2 nil (lambda () (when (process-live-p proc) (delete-process proc))))
        (with-timeout (2 (delete-process proc))
          (while (process-live-p proc)
            (accept-process-output proc 0.05)))))))

(provide 'voxmacs-process)
;;; voxmacs-process.el ends here
