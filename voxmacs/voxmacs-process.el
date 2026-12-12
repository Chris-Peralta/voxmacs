;;; voxmacs-process.el --- Speech helper process -*- lexical-binding: t -*-

;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:

;; Runs Incant, the speech engine, and speaks its protocol, JSON-RPC 2.0
;; framed as LSP's, through `jsonrpc.el'.  voxmacs reaches Incant's
;; daemon through `incant connect', which starts it if none runs (on
;; macOS, Incant.app), so the models and grammars stay loaded across
;; Emacs restarts; with `voxmacs-helper-transport' `stdio' it runs
;; `incant stdio' as its own process.  voxmacs sends each vocabulary it
;; listens with as a grammar, `setGrammar', and listens with it,
;; `setContext'; runtime slots that change, and the user's rules not
;; interactive here, switched off, are sent alone, `updateGrammar'.
;; Recognized phrases come as requests, which voxmacs answers once
;; their commands have run or been refused.  The helper hears the
;; sleep words and the wake phrase itself and reports its state.

;;; Code:

(require 'cl-lib)
(require 'json)
(require 'jsonrpc)
(require 'voxmacs-grammar)
(require 'voxmacs-actions)

(defconst voxmacs-protocol-version 5)

(defconst voxmacs-schema-version 1
  "The grammar schema voxmacs sends.")

(defconst voxmacs--dist
  (expand-file-name "../incant/dist/" (file-name-directory (or load-file-name buffer-file-name)))
  "Where Incant's development build is, beside voxmacs in its source tree.")

(defconst voxmacs--helper-file
  (if (eq system-type 'darwin) "Incant.app/Contents/MacOS/incant" "incant")
  "Where incant is in Incant's dist/ and in a release archive: on macOS inside
Incant.app, the app the microphone permission is Incant's through.")

(defcustom voxmacs-helper-program
  (let ((dev (expand-file-name voxmacs--helper-file voxmacs--dist)))
    (if (file-exists-p dev) dev (locate-user-emacs-file (concat "voxmacs-helper/" voxmacs--helper-file))))
  "Path to incant, the speech engine: a development build in Incant's dist/,
otherwise a release archive unpacked into `user-emacs-directory'."
  :type 'file
  :group 'voxmacs)

(defcustom voxmacs-helper-transport (if (memq system-type '(gnu/linux darwin)) 'daemon 'stdio)
  "How voxmacs runs Incant.
`daemon': Incant's daemon, shared with other clients and kept running
across Emacs restarts, so its models and grammars stay loaded; voxmacs
runs `incant connect', which starts it if none runs.  `stdio': a
process of this Emacs's own, `incant stdio', which exits with it.
Only Linux and macOS have `daemon' so far: Incant reads which program
a client is there only.  On macOS the daemon is Incant.app, which holds
the microphone permission itself; with `stdio' this Emacs's app does,
which many Emacs builds cannot hold, so `stdio' is not recommended on
macOS."
  :type '(choice (const daemon) (const stdio))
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

(defcustom voxmacs-explain-rejections nil
  "Non-nil to have the helper say, for speech that is no command, the
command it came closest to and the first word that did not fit, in
*voxmacs-log*.  It costs the helper a walk of every command for each,
and the command named is among those heard when it is asked, which may
have changed since the speech."
  :type 'boolean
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

(defvar voxmacs--connection nil "The helper's `jsonrpc' connection.")
(defvar voxmacs--sent nil
  "Alist from each vocabulary sent to (KEY GRAMMAR OFF): its
`voxmacs-grammar-protocol-key', the grammar sent for it, and the
templates switched off, `unsent' before any are.")
(defvar voxmacs--grammars-sent nil
  "The vocabularies sent on this connection.  Incant may still hear one
whose `voxmacs--sent' entry a refusal forgot; a phrase of any other is
refused.")
(defvar voxmacs--context nil "The vocabulary the helper listens with.")
(defvar voxmacs--sent-base nil
  "A list of the base change last sent, as `voxmacs-grammar-base-change'
gives it, or nil before one is.")
(defvar voxmacs--refused nil
  "What `voxmacs--send-vocabulary' sent when the helper last refused a
request of it, (BASE VOCABULARY KEY): nothing is sent while it stays so,
as the helper would refuse it again.")
(defvar voxmacs--listening nil "Non-nil once the helper listens with the first vocabulary.")
(defvar voxmacs--muted nil "Non-nil while the helper's microphone is closed.")
(defvar voxmacs--held nil
  "Non-nil with push-to-talk: `hold' while the helper hears, `released'
while it does not.")
(defvar voxmacs--approved t
  "Nil while Incant has not approved this Emacs, as its state last said.")
(defvar voxmacs--sensitive nil
  "Non-nil while a password is read: what is heard stays out of the
log and recordings.")
(defvar voxmacs-event-functions nil
  "Functions called with each message from the helper, as an alist of its
`method' and `params'.")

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
  (and voxmacs--connection (jsonrpc-running-p voxmacs--connection)))

(defun voxmacs-status ()
  "One of `off', `starting', `muted', `asleep' or `awake'."
  (cond ((not (voxmacs-running-p)) 'off)
        ((not voxmacs--listening) 'starting)
        (voxmacs--muted 'muted)
        (t voxmacs-state)))

;;;; The connection

(defclass voxmacs-connection (jsonrpc-process-connection)
  ((log :initarg :log :initform nil
        :documentation "Function called with each message's direction and text, or nil."))
  "A connection to the helper.  Messages are read as alists, and a
`phrase' request reaches the notification dispatcher with its id as
`answer' in its params, to be answered once its commands have run.")

(defun voxmacs--alist (value)
  "VALUE, read by `jsonrpc' with objects as plists, with them as alists."
  (cond ((and (consp value) (keywordp (car value)))
         (cl-loop for (k v) on value by #'cddr
                  collect (cons (intern (substring (symbol-name k) 1)) (voxmacs--alist v))))
        ((vectorp value) (vconcat (mapcar #'voxmacs--alist value)))
        ((eq value :json-false) nil)
        (t value)))

(cl-defmethod jsonrpc-convert-from-endpoint ((conn voxmacs-connection) remote)
  (let ((message (cl-call-next-method)))
    (when-let* ((log (slot-value conn 'log)))
      (funcall log "<-" (or (plist-get remote :jsonrpc-json) (prin1-to-string message))
               (plist-get message :method)))
    (dolist (key '(:params :result))
      (when (plist-member message key)
        (setq message (plist-put message key (voxmacs--alist (plist-get message key))))))
    (when (and (equal (plist-get message :method) "phrase") (plist-get message :id))
      (let ((id (plist-get message :id)))
        (cl-remf message :id)
        (setq message (plist-put message :params (cons (cons 'answer id) (plist-get message :params))))))
    message))

(cl-defmethod jsonrpc-convert-to-endpoint ((conn voxmacs-connection) message subtype)
  (when-let* ((log (slot-value conn 'log)))
    (funcall log "->" (format "%s %s%s" subtype (or (plist-get message :method) "")
                              (let ((params (plist-get message :params)))
                                (if (assq 'grammar params)
                                    (format " %s (grammar)" (alist-get 'name params))
                                  (let ((print-length 8)) (format " %S" (or params (plist-get message :id)))))))))
  (cl-call-next-method))

(defun voxmacs-connect (name command &rest args)
  "A `voxmacs-connection' to the helper run as COMMAND, named NAME.
ARGS are more initargs.  Its standard error goes to *voxmacs-log*."
  (apply #'make-instance 'voxmacs-connection
         :name name
         :process (make-process :name name
                                :command command
                                :connection-type 'pipe
                                :coding 'binary
                                :noquery t
                                :stderr (make-pipe-process :name (concat name "-stderr")
                                                           :noquery t
                                                           :filter #'voxmacs--stderr-filter))
         (append (when (fboundp 'jsonrpc--events-buffer-config) '(:events-buffer-config (:size 0)))
                 args)))

(defun voxmacs-initialize-params (&rest more)
  "The params of `initialize', and MORE."
  `((protocolVersion . ,voxmacs-protocol-version)
    (schemaVersion . ,voxmacs-schema-version)
    (clientName . "voxmacs")
    ,@more))

(defun voxmacs--request (method params &optional then refused)
  "Ask the helper METHOD with PARAMS, calling THEN with the result.  An
error is reported, after calling REFUSED with it.  The reply may take
as long as a first start's model download, so it has no deadline."
  (when (voxmacs-running-p)
    (jsonrpc-async-request voxmacs--connection method params
                           :success-fn (or then #'ignore)
                           :error-fn (lambda (err)
                                       (when refused (funcall refused err))
                                       (message "voxmacs: helper refused %s: %s" method (plist-get err :message)))
                           :timeout nil)))

;;;; Sending

(defun voxmacs--set (switches)
  "Ask the helper to set SWITCHES, an alist of the fields of `state'."
  (voxmacs--request "set" switches))

(defun voxmacs--changed-lists (old new)
  "The lists NEW, a grammar, changes from OLD when nothing else changed,
as an alist of (NAME . ENTRIES), or t when more changed."
  (let ((rest (lambda (g) (assq-delete-all 'lists (copy-alist g)))))
    (if (not (equal (funcall rest old) (funcall rest new)))
        t
      (let ((old-lists (alist-get 'lists old))
            (new-lists (alist-get 'lists new)))
        (if (not (equal (mapcar #'car old-lists) (mapcar #'car new-lists)))
            t
          (seq-remove (lambda (l) (equal (cdr l) (alist-get (car l) old-lists))) new-lists))))))

(defun voxmacs--send-grammar (vocab refused)
  "Send VOCAB's grammar unless the helper has it as it is now: whole, or
only the runtime slots that changed and the user's rules switched off
here, in one `updateGrammar'.  REFUSED is called if the helper refuses
it."
  (let* ((key (voxmacs-grammar-protocol-key vocab))
         (sent (alist-get vocab voxmacs--sent))
         (name (symbol-name vocab))
         (off (voxmacs-grammar-switched-off vocab))
         ;; Incant keeps a grammar's templates switched off across connections.
         (off-changed (not (equal off (if sent (nth 2 sent) 'unsent))))
         (grammar (unless (equal key (car sent)) (voxmacs-grammar-protocol-vocabulary vocab)))
         (lists (cond ((not grammar) nil)
                      (sent (voxmacs--changed-lists (nth 1 sent) grammar))
                      (t t))))
    ;; Recorded before sending: a refusal read while sending forgets it.
    (setf (alist-get vocab voxmacs--sent) (list key (or grammar (nth 1 sent)) off))
    (cl-pushnew vocab voxmacs--grammars-sent)
    (when (eq lists t)
      (voxmacs--request "setGrammar" `((name . ,name) (grammar . ,grammar)) nil refused))
    (when (or (consp lists) off-changed)
      (voxmacs--request "updateGrammar"
                        `((name . ,name)
                          ,@(when (consp lists) `((lists . ,lists)))
                          ,@(when off-changed `((off . ,(vconcat off)))))
                        nil refused))))

(defconst voxmacs--taken-back -32003
  "The helper's error for a change taken back with an earlier one that it
could not build: the change itself may be sent again.")

(defun voxmacs--forget-refused (state err)
  "The helper refused, with ERR, a request sent in STATE: it forgets the
changes waiting with it, so everything goes again, whole: soon when the
change was only taken back with another, else once STATE changes."
  (if (eql (plist-get err :code) voxmacs--taken-back)
      (voxmacs--send-again)
    (setq voxmacs--sent nil
          voxmacs--context nil
          voxmacs--sent-base nil
          voxmacs--refused state)))

(defun voxmacs--send-again ()
  "Forget what was sent and refused, and send it all again, whole, soon."
  (setq voxmacs--sent nil
        voxmacs--context nil
        voxmacs--sent-base nil
        voxmacs--refused nil)
  (run-at-time 0 nil (lambda () (when (voxmacs-running-p) (voxmacs--send-vocabulary)))))

(defun voxmacs-context-vocabulary ()
  "The vocabulary the helper listens with awake: asleep it hears only the
wake phrase, whatever it is."
  (let ((voxmacs-state 'awake)) (voxmacs-listening-vocabulary)))

(defun voxmacs--send-vocabulary (&optional force)
  "Give the helper the vocabulary voxmacs listens with now, if it changed.
FORCE sends it even while a chain waits."
  (voxmacs--update-slots)
  (let* ((base (voxmacs-grammar-base-change))
         (vocab (voxmacs-context-vocabulary))
         (state (list base vocab (voxmacs-grammar-protocol-key vocab)))
         (refused (lambda (err) (voxmacs--forget-refused state err))))
    (unless (equal state voxmacs--refused)
      (unless (equal (list base) voxmacs--sent-base)
        (setq voxmacs--sent-base (list base))
        (voxmacs--request "setBase" `((change . ,(or base (make-hash-table)))) nil refused))
      ;; A chain is heard with one vocabulary.
      (when (or force (not (voxmacs--chain-waiting-p)))
        (voxmacs--send-grammar vocab refused)
        (unless (eq vocab voxmacs--context)
          (setq voxmacs--context vocab)
          (voxmacs--request "setContext" `((grammars . ,(vector (symbol-name vocab))))
                            (lambda (_)
                              (unless voxmacs--listening
                                (setq voxmacs--listening t)
                                (message "voxmacs: listening")
                                (force-mode-line-update t)))
                            refused))))))

(defcustom voxmacs-warm-count 3
  "How many recognizers the helper builds ahead, while Emacs is idle, for
the other speech modes, once one was used, and the vocabulary heard
once the mode of a family or of a table of `voxmacs-define-commands'
turns on, so the first command after it is heard at once.  Each costs
memory and a build of 0.4 to 1 s, several seconds for mixed mode's."
  :type 'natnum
  :group 'voxmacs)

(defvar voxmacs--warm-timer nil)

(defvar voxmacs--warmed nil
  "(VOCABULARY TICK TABLES) of the last warming, so each is done once.")

(defun voxmacs--warm ()
  "Have the helper build, without switching to them, up to
`voxmacs-warm-count' vocabularies: first those of the other speech modes
once one was used, since speech follows a switch to one at once, then
those heard when one more conditional table's mode turns on.  The idle timer `voxmacs--start'
sets runs it."
  (if (not (voxmacs-running-p))
      (when (timerp voxmacs--warm-timer)
        (cancel-timer voxmacs--warm-timer)
        (setq voxmacs--warm-timer nil))
    (when voxmacs--listening
      (with-current-buffer (window-buffer (selected-window))
        (let* ((vocab (voxmacs-context-vocabulary))
               (modes (take voxmacs-warm-count (voxmacs--warm-modes)))
               (candidates (take (- voxmacs-warm-count (length modes)) (voxmacs--warm-candidates)))
               (key (list vocab voxmacs-grammar--runtime-tick modes (mapcar #'car candidates))))
          (unless (equal voxmacs--warmed key)
            (setq voxmacs--warmed key)
            (let ((names (append (mapcar #'voxmacs--warm-mode modes)
                                 (seq-map-indexed (lambda (candidate i) (voxmacs--warm-one vocab candidate i))
                                                  candidates))))
              (when names
                (voxmacs--request "warmContext"
                                  `((contexts . ,(vconcat (mapcar #'vector names)))))))))))))

(defun voxmacs--warm-modes ()
  "The vocabularies of the speech modes not heard now, once one was used
and when the helper can dictate."
  (when (and voxmacs--speech-modes-used voxmacs-dictation-available)
    (let ((now (voxmacs-context-vocabulary)))
      (delete now (delete-dups
                   (mapcar (lambda (mode) (let ((voxmacs-speech-mode mode)) (voxmacs-context-vocabulary)))
                           '(dictation mixed command)))))))

(defun voxmacs--warm-mode (vocab)
  "Send the helper VOCAB under its own name, so a switch to it sends
nothing new, and return the name."
  (voxmacs--send-grammar vocab (lambda (_) (setf (alist-get vocab voxmacs--sent nil t) nil)))
  (symbol-name vocab))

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

(defun voxmacs--warm-one (vocab candidate i)
  "Send the helper VOCAB as heard once CANDIDATE's table turns on, as
the grammar named for VOCAB and I, and return its name.  A family not
read yet is read without registering it."
  (pcase-let* ((`(,table . ,family) candidate)
               (rows (voxmacs--conditional-words (lambda (tb c) (or (eq tb table) (voxmacs--holds-p c)))))
               (commands (assq 'commands rows))
               (name (format "%s~%d" vocab i)))
    (when family
      (setcdr commands (sort (append (mapcar #'car (voxmacs--family-rows family)) (cdr commands)) #'string<)))
    (let* ((voxmacs-grammar--runtime-slots (append (voxmacs--row-slot-words rows) voxmacs-grammar--runtime-slots))
           (grammar (voxmacs-grammar-protocol-vocabulary vocab)))
      (voxmacs--request "setGrammar" `((name . ,name) (grammar . ,grammar))))
    name))

(defvar voxmacs--engine-asleep nil
  "Whether the helper, as it last said, is asleep.")

(defun voxmacs--on-state-change (state)
  (when (voxmacs-running-p)
    (unless (eq (eq state 'asleep) voxmacs--engine-asleep)
      (setq voxmacs--engine-asleep (eq state 'asleep))
      (voxmacs--set `((asleep . ,(or voxmacs--engine-asleep :json-false)))))
    (voxmacs--send-vocabulary)))

(defun voxmacs--on-grammar-change ()
  (when (voxmacs-running-p) (voxmacs--send-vocabulary)))

(add-hook 'voxmacs-grammar-change-hook #'voxmacs--on-grammar-change)

(defun voxmacs--after-command ()
  "Send the vocabulary if the command changed it: another buffer or window,
a major or minor mode, a parser, a forced language, then the replies
to the phrases it ran."
  (when (voxmacs-running-p)
    (voxmacs--send-vocabulary)
    (voxmacs--send-replies)))

;;;; Receiving

(defun voxmacs--stderr-filter (proc chunk)
  (voxmacs--lines proc chunk (lambda (line) (voxmacs--log "stderr %s" line))))

(defvar voxmacs--phrases nil "Phrases heard and not run yet, oldest first.")
(defvar voxmacs--running-phrases nil)

(defun voxmacs--notification (_conn method params)
  "Handle METHOD, a notification or a phrase to answer, with PARAMS."
  (let ((method (if (symbolp method) (symbol-name method) method)))
    (run-hook-with-args 'voxmacs-event-functions `((method . ,method) (params . ,params)))
    (let-alist params
      (pcase method
        ("phrase"
         (setq voxmacs--phrases (append voxmacs--phrases (list params)))
         (run-at-time 0 nil #'voxmacs--run-phrases))
        ("state" (voxmacs--engine-state params))
        ("rejected" (when (and voxmacs-explain-rejections (not voxmacs--sensitive) (length> .text 0))
                      (voxmacs--explain-rejection .text)))
        ("audioLevel" (voxmacs--report-level params))
        ("log"
         (if (equal .level "info")
             (message "voxmacs: Incant: %s" .message)
           (message "voxmacs: helper %s%s: %s" .level (if .code (format " %s" .code) "") .message)))))))

(defun voxmacs--log-message (direction text &optional method)
  "Log a message to or from the helper, TEXT, in DIRECTION, without the
words heard while a password is read.  METHOD is a received message's."
  (voxmacs--log "%s %s" direction
                (if (and voxmacs--sensitive (member method '("phrase" "partial" "rejected")))
                    (format "%s (words not logged: a password is read)" method)
                  text)))

;;;; Rejections

(defun voxmacs--explain-rejection (text)
  "Log the command TEXT, speech that was no command, came closest to."
  (voxmacs--request "parse" `((text . ,text))
                    (lambda (result)
                      (let-alist result
                        (when .closest
                          (voxmacs--log "%S came closest to %s of %s: %d words matched%s"
                                        text .closest.id .closest.grammar .closest.matched
                                        (if .closest.unfitted (format ", %S did not fit" .closest.unfitted) "")))))))

;;;; Focus

(defvar voxmacs--focused 'unknown
  "Whether an Emacs frame had focus when voxmacs last told Incant.")

(defun voxmacs--send-focus ()
  "Tell Incant whether this Emacs has focus, so the commands heard are
its own while it has: `after-focus-change-function' runs it.  Another
client, such as one for the whole computer, says when another program
has focus.  A terminal frame that cannot tell (`unknown') says nothing."
  (when-let* ((states (delq 'unknown (mapcar #'frame-focus-state (frame-list)))))
    (let ((focused (and (memq t states) t)))
      (unless (eq focused voxmacs--focused)
        (setq voxmacs--focused focused)
        (when (voxmacs-running-p)
          (voxmacs--set `((focused . ,(or focused :json-false)))))))))

;;;; Sensitive input

(defun voxmacs--send-sensitive ()
  "Tell Incant whether a password is read, so it keeps what it hears out
of its log, its observers and recordings.  `read-passwd-mode-hook' runs
it; a prompt in a terminal (`term', `vterm') it cannot tell apart."
  (let ((on (and (bound-and-true-p read-passwd-mode) t)))
    (setq voxmacs--sensitive on)
    (run-hook-with-args 'voxmacs-event-functions `((method . "sensitive") (params . ((on . ,on)))))
    (when (voxmacs-running-p)
      (voxmacs--set `((sensitive . ,(or on :json-false)))))))

(defconst voxmacs--kept-snapshots 8
  "The most utterances whose screen voxmacs keeps: a chain another client
drops never sends voxmacs its last phrase.")

(defun voxmacs--run-snapshot-for (chain place runs)
  "The screen a phrase of utterance CHAIN, at PLACE of RUNS, names: as it
was at voxmacs's first phrase of it, when the utterance's commands are
several clients'.  It is kept until its last phrase is answered."
  (when (and chain (> runs 1))
    (if-let* ((kept (assq chain voxmacs--chain-snapshots)))
        (cdr kept)
      (when (< (1+ place) runs)
        (let ((snapshot (with-current-buffer (window-buffer (selected-window))
                          (funcall voxmacs-screen-snapshot-function))))
          (push (cons chain snapshot) voxmacs--chain-snapshots)
          (dolist (old (nthcdr voxmacs--kept-snapshots voxmacs--chain-snapshots))
            (voxmacs--release-chain (car old)))
          snapshot)))))

(defun voxmacs--release-chain (chain)
  "Forget the screen kept for utterance CHAIN."
  (when-let* ((kept (assq chain voxmacs--chain-snapshots)))
    (voxmacs-release-snapshot (cdr kept))
    (setq voxmacs--chain-snapshots (delq kept voxmacs--chain-snapshots))))

(defun voxmacs--run-phrases ()
  "Run the phrases heard, in order.  They run outside the process filter,
where a command could not wait for another process's output."
  (unless voxmacs--running-phrases
    (let ((voxmacs--running-phrases t))
      (while voxmacs--phrases
        (let-alist (pop voxmacs--phrases)
          (let ((answer (when .answer (list .answer (max 1 (length .commands))
                                            ;; Its snapshot goes with the utterance's last phrase or a refusal.
                                            (and .chain (cons .chain (>= (1+ (or .place 0)) (or .runs 1)))))))
                (unsent (voxmacs--unsent-grammar .commands))
                (snapshot (voxmacs--run-snapshot-for .chain (or .place 0) (or .runs 1))))
            (cond
             (unsent
              (voxmacs--log "refused a phrase of grammar %S, which voxmacs never sent" unsent)
              (voxmacs--answer answer 'rejected (format "voxmacs sent no grammar %s" unsent)))
             ((voxmacs--stale-p .commands)
              (voxmacs--log "dropped %S, heard before voxmacs listened otherwise"
                            (if voxmacs--sensitive "(words not logged)" .text))
              (voxmacs--answer answer 'rejected "dropped: heard before voxmacs listened otherwise"))
             ;; No commands leaves the parse to voxmacs.
             (t (voxmacs-execute .text (and (length> .commands 0) (voxmacs-parse-lists .commands))
                                 answer snapshot)))))))))

(defun voxmacs--unsent-grammar (commands)
  "The name of a grammar one of COMMANDS comes from that voxmacs never
sent, or nil: voxmacs runs only what it sent."
  (seq-some (lambda (c)
              (let ((grammar (alist-get 'grammar (alist-get 'command c))))
                (and grammar (not (equal grammar ""))
                     (not (seq-some (lambda (sent) (equal grammar (symbol-name sent))) voxmacs--grammars-sent))
                     grammar)))
            commands))

(defun voxmacs--stale-p (commands)
  "Whether COMMANDS, a phrase's, were heard before voxmacs went to sleep
or listened with another vocabulary since."
  (or (eq voxmacs-state 'asleep)
      (seq-some (lambda (c)
                  (let ((grammar (alist-get 'grammar (alist-get 'command c))))
                    (and grammar (not (equal grammar "")) voxmacs--context
                         (not (equal grammar (symbol-name voxmacs--context))))))
                commands)))

(defun voxmacs--request-dispatcher (_conn method _params)
  (if (eq method 'ping)
      '(:alive t)
    (jsonrpc-error :code -32601 :message (format "voxmacs answers no %s" method))))

(defun voxmacs--engine-state (state &optional starting)
  "Take the helper's STATE, as its `state' notification says it.
STARTING, from `initialize', keeps voxmacs's sleep, which it has asked
the helper for."
  (let-alist state
    (setq voxmacs--muted .muted
          voxmacs--held (and .pushToTalk (if .held 'hold 'released)))
    (when (and (seq-contains-p .changed "owner") (not (eq .owner t)))
      (message "voxmacs: another Emacs took over speech; M-x voxmacs-off, then M-x voxmacs-on, takes it back"))
    (unless (eq (eq .approved t) voxmacs--approved)
      (setq voxmacs--approved (eq .approved t))
      ;; What Incant refused before is taken now.
      (when (and voxmacs--approved (not starting))
        (voxmacs--send-again))
      (message (if voxmacs--approved "voxmacs: Incant approved this Emacs"
                 "voxmacs: Incant has not approved this Emacs: run `incant allow' in a shell")))
    (unless starting
      (setq voxmacs--engine-asleep (eq .asleep t))
      (voxmacs-set-state (if voxmacs--engine-asleep 'asleep 'awake)))
    (force-mode-line-update t)))

(defun voxmacs--answer (answer result message)
  "Answer the helper's phrase ANSWER, (ID REMAINING (CHAIN . LAST)), once
its commands have run: refused at the first that is RESULT `failed' or
`rejected', saying MESSAGE."
  (when (and (car answer) (voxmacs-running-p))
    (let ((id (car answer))
          (chain (nth 2 answer)))
      (cond ((memq result '(failed rejected))
             (setcar answer nil)
             (when chain (voxmacs--release-chain (car chain)))
             (voxmacs--reply :id id :error `(:code 1 :message ,(or message (symbol-name result)))))
            ((<= (cl-decf (cadr answer)) 0)
             (setcar answer nil)
             (when (cdr chain) (voxmacs--release-chain (car chain)))
             (voxmacs--reply :id id :result nil))))))

(defvar voxmacs--replies nil
  "Replies to phrases, held until the vocabulary their commands changed is sent.")

(defun voxmacs--reply (&rest reply)
  "Send REPLY once the command it answers has run: the helper hears what
follows it with the vocabulary sent before."
  (unless voxmacs--replies
    (run-at-time 0 nil #'voxmacs--send-replies))
  (setq voxmacs--replies (append voxmacs--replies (list reply))))

(defun voxmacs--send-replies ()
  (when voxmacs--replies
    (let ((replies voxmacs--replies))
      (setq voxmacs--replies nil)
      (when (voxmacs-running-p)
        (with-current-buffer (window-buffer (selected-window))
          (voxmacs--send-vocabulary))
        (dolist (reply replies)
          (apply #'jsonrpc-connection-send voxmacs--connection reply))))))

(setq voxmacs--answer-function #'voxmacs--answer)

;;;; Microphone level

(defvar voxmacs--level-requested nil
  "Non-nil while `voxmacs-check-microphone' waits for its report.")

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
  (let ((token (list 'check)))
    (setq voxmacs--level-requested token)
    (voxmacs--request "checkAudio" nil)
    (run-at-time voxmacs--level-timeout nil
                 (lambda ()
                   (when (eq voxmacs--level-requested token)
                     (setq voxmacs--level-requested nil)
                     (message "voxmacs: the microphone check got too little audio; see *voxmacs-log*")))))
  (message "voxmacs: measuring the microphone; say something for five seconds"))

(defun voxmacs--report-level (level)
  (let-alist level
    (let* ((requested (and .requested voxmacs--level-requested))
           (problems (if requested
                         (append .problems nil)
                       (remove "no_speech" (append .problems nil))))
           (advice (mapconcat (lambda (p) (alist-get p voxmacs--level-advice p nil #'equal))
                              problems "; ")))
      (cond (requested
             (setq voxmacs--level-requested nil)
             (message "voxmacs: microphone speech %s dBFS, noise %s dBFS: %s"
                      .speechDb .noiseDb (if problems advice "fine")))
            (problems
             (message "voxmacs: microphone: %s (M-x voxmacs-check-microphone measures again)"
                      advice))))))

;;;; Microphone, mute and push-to-talk

(defun voxmacs--running-or-error ()
  (unless (voxmacs-running-p) (user-error "voxmacs is off")))

(defun voxmacs-mute ()
  "Close the microphone until `voxmacs-unmute': nothing is heard, not even
the wake phrase."
  (interactive)
  (voxmacs--running-or-error)
  (voxmacs--set '((muted . t))))

(defun voxmacs-unmute ()
  "Open the microphone `voxmacs-mute' closed."
  (interactive)
  (voxmacs--running-or-error)
  (voxmacs--set '((muted . :json-false))))

(defun voxmacs-toggle-mute ()
  "Close the microphone, or open it again."
  (interactive)
  (if voxmacs--muted (voxmacs-unmute) (voxmacs-mute)))

(defun voxmacs-hold ()
  "Push to talk: hear from now until `voxmacs-release'.  Once held, the
helper hears only while held, until `voxmacs-listen-always'."
  (interactive)
  (voxmacs--running-or-error)
  (voxmacs--set '((pushToTalk . t) (held . t))))

(defun voxmacs-release ()
  "Stop hearing, ending what was said at once."
  (interactive)
  (voxmacs--running-or-error)
  (voxmacs--set '((held . :json-false))))

(defun voxmacs-listen-always ()
  "Hear without holding again, after `voxmacs-hold'."
  (interactive)
  (voxmacs--running-or-error)
  (voxmacs--set '((pushToTalk . :json-false))))

(defun voxmacs-select-microphone ()
  "Choose the microphone the helper listens to.  The helper keeps the
choice, for every later start."
  (interactive)
  (voxmacs--running-or-error)
  (let-alist (voxmacs--alist (jsonrpc-request voxmacs--connection "listMicrophones" nil))
    (let* ((default "System default")
           (names (cons default (mapcar (lambda (d) (alist-get 'name d)) .devices)))
           (choice (completing-read (format "Microphone (now %s): " (if (equal .chosen "") default .chosen))
                                    names nil t)))
      (voxmacs--request "setMicrophone" `((id . ,(if (equal choice default) "" choice)))
                        (lambda (_) (message "voxmacs: listening to %s" choice))))))

(defvar voxmacs--missing-key-message)

(defun voxmacs--on-shutdown (conn)
  (let ((proc (jsonrpc--process conn)))
    (voxmacs--log "process exited: %s %s" (process-status proc) (process-exit-status proc))
    (when (and (eq conn voxmacs--connection) (not (process-get proc 'stopping)))
      (if (and (eq (process-status proc) 'signal) (eql (process-exit-status proc) 6)
               (voxmacs--app-lacks-mic-key-p))
          (message "%s; see *voxmacs-log*" voxmacs--missing-key-message)
        (message "voxmacs: helper exited unexpectedly (status %s); see *voxmacs-log*"
                 (process-exit-status proc))))
    (when (eq conn voxmacs--connection)
      (mapc #'voxmacs--release-chain (mapcar #'car voxmacs--chain-snapshots))
      (setq voxmacs--connection nil voxmacs--listening nil voxmacs--sent nil voxmacs--grammars-sent nil
            voxmacs--context nil voxmacs--phrases nil
            voxmacs--sent-base nil voxmacs--refused nil voxmacs--level-requested nil voxmacs--muted nil voxmacs--held nil
            voxmacs-dictation-available t))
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
  (when (and (eq system-type 'darwin) (eq voxmacs-helper-transport 'stdio) voxmacs-macos-check)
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
  (when (eq system-type 'windows-nt)
    (user-error "voxmacs: Incant runs on Linux and macOS, not Windows"))
  (when (and (eq voxmacs-helper-transport 'daemon) (not (memq system-type '(gnu/linux darwin))))
    (user-error "voxmacs: Incant's daemon runs on Linux and macOS only so far; set `voxmacs-helper-transport' to `stdio'"))
  (unless (file-executable-p voxmacs-helper-program)
    (user-error "voxmacs: helper not found at %s; M-x voxmacs-install-helper downloads it"
                voxmacs-helper-program))
  (when (and (eq system-type 'darwin) (eq voxmacs-helper-transport 'daemon)
             (not (string-match-p "\\.app/Contents/MacOS/[^/]+\\'" (file-truename voxmacs-helper-program))))
    (user-error "voxmacs: on macOS Incant's daemon is Incant.app, and %s is not in one; M-x voxmacs-install-helper installs it, or set `voxmacs-helper-transport' to `stdio'"
                voxmacs-helper-program))
  (voxmacs--macos-check)
  (setq voxmacs--listening nil voxmacs--sent nil voxmacs--grammars-sent nil voxmacs--context nil
        voxmacs--sent-base nil voxmacs--refused nil voxmacs--replies nil
        voxmacs--warmed nil voxmacs--muted nil voxmacs--held nil voxmacs--engine-asleep nil voxmacs--approved t)
  (voxmacs-set-state 'awake)
  (unless (timerp voxmacs--warm-timer)
    (setq voxmacs--warm-timer (run-with-idle-timer 2 t #'voxmacs--warm)))
  (setq voxmacs--connection
        (voxmacs-connect "incant"
                         `(,voxmacs-helper-program
                           ,(if (eq voxmacs-helper-transport 'daemon) "connect" "stdio")
                           ,@(unless voxmacs-normalize-microphone '("-front-end" "none"))
                           ,@voxmacs-helper-args)
                         :log #'voxmacs--log-message
                         :notification-dispatcher #'voxmacs--notification
                         :request-dispatcher #'voxmacs--request-dispatcher
                         :on-shutdown #'voxmacs--on-shutdown))
  (let ((conn voxmacs--connection))
    (jsonrpc-async-request
     conn "initialize"
     (voxmacs-initialize-params '(role . "owner"))
     :success-fn (lambda (result)
                   (let-alist result
                     (setq voxmacs-dictation-available (eq .capabilities.dictation t))
                     (when (eq conn voxmacs--connection)
                       (voxmacs--engine-state .state t)
                       (when (bound-and-true-p read-passwd-mode) (voxmacs--send-sensitive))
                       (setq voxmacs--focused 'unknown)
                       (voxmacs--send-focus)
                       (voxmacs--send-vocabulary t))))
     :error-fn (lambda (err)
                 (message "voxmacs: the helper refused to start: %s; stopping it" (plist-get err :message))
                 (when (eq conn voxmacs--connection) (voxmacs--stop t)))
     :timeout voxmacs-start-timeout
     :timeout-fn (lambda ()
                   (message "voxmacs: the helper did not answer; if it is old, M-x voxmacs-install-helper updates it")))))

(defun voxmacs--restart ()
  "Restart the helper, keeping the sleep state."
  (let ((state voxmacs-state))
    (voxmacs--stop)
    (voxmacs--start)
    (voxmacs-set-state state)))

(defun voxmacs--stop (&optional no-wait)
  "Stop the helper, killing it if it is still alive after 2 s: leave
Incant's daemon, which keeps running for the next start, or ask a
process of voxmacs's own to shut down.  With NO-WAIT, as from inside the
process filter, return at once."
  (when (voxmacs-running-p)
    (let* ((conn voxmacs--connection)
           (proc (jsonrpc--process conn)))
      (process-put proc 'stopping t)
      (if (member "connect" (process-command proc))
          (ignore-errors (process-send-eof proc))
        (ignore-errors (jsonrpc-async-request conn "shutdown" nil :success-fn #'ignore :error-fn #'ignore
                                              :timeout-fn #'ignore)))
      (if no-wait
          (run-at-time 2 nil (lambda () (when (process-live-p proc) (delete-process proc))))
        (with-timeout (2 (delete-process proc))
          (while (process-live-p proc)
            (accept-process-output proc 0.05)))
        ;; The sentinel cleans up when Emacs next reads process output.
        (accept-process-output nil 0)))))

(provide 'voxmacs-process)
;;; voxmacs-process.el ends here
