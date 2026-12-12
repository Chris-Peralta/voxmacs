;;; voxmacs-act.el --- Tome's actions on targets -*- lexical-binding: t -*-

;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:

;; Actions (`voxmacs-define-action') act on targets, which this resolves
;; and runs as one voice command each.  Targets may be in any visible
;; window: edits happen there without moving focus, while actions that
;; place the cursor select the target's window.  Also the functions a
;; user's phony rule acts on a `voxmacs-target' with, as Cursorless's
;; public Talon API.

;;; Code:

(require 'cl-lib)
(require 'pulse)
(require 'cursorfree-core)
(require 'multiple-cursors)
(require 'voxmacs-actions)
(require 'voxmacs-words)
(require 'voxmacs-reader)
(require 'voxmacs-dictate)
(require 'voxmacs-scopes)
(require 'voxmacs-hats)
(require 'voxmacs-targets)

(defcustom voxmacs-flash-duration 0.15
  "Seconds to highlight a target before a destructive action; 0 disables."
  :type 'number
  :group 'voxmacs)

(defface voxmacs-flash '((t :inherit pulse-highlight-start-face)) "Target flash.")

(defcustom voxmacs-changed-duration 0.6
  "Seconds to highlight what a voice command changed; 0 disables.  Text
typed at the cursor is not highlighted."
  :type 'number
  :group 'voxmacs)

(defface voxmacs-changed '((t :inherit highlight)) "What a voice command changed.")

(defmacro voxmacs-define-action (name arglist docstring &rest body)
  "Define the action NAME, a word the vocabulary's action slots bind, and
the command `voxmacs-say-NAME', which acts on the selection or the
cursor.  BODY takes the targets, as cursorfree
targets, then the keywords ARGLIST names from :position, :dests (the
destinations), :name, :snippet, :formatter and :here.  Afterwards \"that\" names
the targets, or what the body passed to `voxmacs-that'.
BODY may start with:
  :cursor t          leave cursors on the targets, in their window
  :needs-content t   refuse an empty target
  :flash t           highlight the targets first
  :source t          remember the targets for the \"source\" mark
  :here t            pass the cursors before the action as :here
  :check FN          FN of the targets gives a reason to refuse, or nil
  :prepare FN        FN of the targets gives (TARGETS . FLASH) to act on
  :spec FN           FN rewrites the parsed target before resolving it
  :redirect FN       FN of the parsed command gives (ACTION . COMMAND)
                     to run instead
  :default-dests FN  FN gives the destinations when none was said
  :on-nothing FN     run FN when there are no targets, instead of failing
  :direct t          run outside the undo history, changing no text
  :accepts-text t    a store or literal target is put at the destinations
  :after-store NAME  with a store destination, run action NAME on the
                     targets after storing them
  :cursorless (LABEL THEIRS OURS)  how it differs from Cursorless or
                     Talon, a row of the documentation's table under
                     LABEL, or NAME when LABEL is nil"
  (declare (indent 2) (doc-string 3))
  (voxmacs--definition 'voxmacs--actions name arglist docstring body))

(defun voxmacs--hats-of (command)
  "The hats COMMAND names, each (COLOR LETTER SHAPE)."
  (let (hats)
    (named-let walk ((x command))
      (when (consp x)
        (when (and (keywordp (car x)) (plist-get x :letter) (plist-member x :color))
          (push (list (plist-get x :color) (plist-get x :letter) (plist-get x :shape)) hats))
        (while (consp x)
          (walk (car x))
          (setq x (cdr x)))))
    hats))

(defun voxmacs--snapshot-hats (commands)
  "(HAT . MARKERS) for each hat COMMANDS name that is on the screen now."
  (delq nil (mapcar (lambda (hat)
                      (when-let* ((region (voxmacs-hats-resolve (nth 0 hat) (voxmacs-words-letter-char (nth 1 hat))
                                                                (nth 2 hat))))
                        ;; Text inserted at either edge stays outside.
                        (cons hat (cons (copy-marker (car region) t) (copy-marker (cdr region))))))
                    (delete-dups (mapcan #'voxmacs--hats-of commands)))))

(setq voxmacs-chain-snapshot-function #'voxmacs--snapshot-hats
      voxmacs-screen-snapshot-function #'voxmacs-hats-snapshot)

(defun voxmacs--edit (fn &optional buffers flash)
  "Call FN as one voice command, undone as one step in the current buffer
and BUFFERS.  FN returns marker pairs (BEG . END) around what \"that\"
names afterwards.  FLASH, marker pairs about to be removed, are
highlighted first when this runs as `voxmacs-voice-command'; a command
answering a prompt edits at once."
  (when (and flash voxmacs-loop--queued (> voxmacs-flash-duration 0))
    (let ((overlays (voxmacs--highlight flash 'voxmacs-flash)))
      (unwind-protect (progn (redisplay) (sleep-for voxmacs-flash-duration))
        (mapc #'delete-overlay overlays))))
  (let* ((buffers (delete-dups (cons (current-buffer) buffers)))
         (ticks (mapcar #'buffer-chars-modified-tick buffers))
         (cursor (if (use-region-p) (region-beginning) (point))))
    (voxmacs--undoable buffers (lambda () (setq voxmacs--that (funcall fn))))
    (voxmacs--show-changes cursor (seq-filter (lambda (r)
                                         (let* ((b (marker-buffer (car r)))
                                                (i (seq-position buffers b)))
                                           (and b (or (null i) (/= (buffer-chars-modified-tick b) (nth i ticks))))))
                                       voxmacs--that)))
  nil)

(defun voxmacs--highlight (regions face)
  "Overlays with FACE on REGIONS, marker pairs."
  (mapcar (lambda (r)
            (let ((ov (make-overlay (car r) (cdr r) (marker-buffer (car r)))))
              (overlay-put ov 'face face)
              ov))
          regions))

(defun voxmacs--shown-p (pos buffer)
  "Whether a window shows POS in BUFFER, or will once it follows point."
  (with-current-buffer buffer
    (seq-some (lambda (w)
                (or (= pos (window-point w))
                    (and (>= pos (window-start w))
                         (< pos (save-excursion
                                  (goto-char (window-start w))
                                  (vertical-motion (window-body-height w) w)
                                  (point))))))
              (get-buffer-window-list buffer nil 'visible))))

(defun voxmacs--show-changes (cursor regions)
  "Highlight REGIONS, marker pairs around changed text, other than text
typed at CURSOR, and say where the first is when no window shows it."
  (let ((typed (lambda (r) (and (eq (marker-buffer (car r)) (current-buffer))
                                (= (car r) cursor) (= (cdr r) (point))))))
    (when (> voxmacs-changed-duration 0)
      (when-let* ((overlays (voxmacs--highlight (seq-remove (lambda (r) (or (= (car r) (cdr r)) (funcall typed r))) regions)
                                                'voxmacs-changed)))
        (run-with-timer voxmacs-changed-duration nil #'mapc #'delete-overlay overlays)))
    (when-let* ((hidden (seq-find (lambda (r) (not (voxmacs--shown-p (car r) (marker-buffer (car r))))) regions)))
      (let ((buffer (marker-buffer (car hidden))))
        (message "voxmacs: changed line %d%s"
                 (with-current-buffer buffer (line-number-at-pos (car hidden)))
                 (if (eq buffer (window-buffer)) "" (format " of %s" (buffer-name buffer))))))))

(defun voxmacs--type (string)
  "Insert STRING at point, replacing an active region.  Return markers
around it."
  (voxmacs-dictate-delete-selection)
  (let ((beg (point-marker)))
    (insert string)
    (cons beg (point-marker))))

(defun voxmacs--type-command (string)
  "Type STRING as one voice command."
  (voxmacs--edit (lambda () (list (voxmacs--type string)))))

;;;; Running actions

(defun voxmacs--act (action spec)
  "Run ACTION on the targets SPEC, a parsed action plist, names, or on
the selection or the cursor when SPEC is nil."
  (voxmacs--run-action action (or spec '(:modifiers nil :mark "this"))))

(setq voxmacs-action-function #'voxmacs--act)

(defun voxmacs--run-action (action spec)
  "Resolve the targets in SPEC, a parsed action plist, and run ACTION."
  (let ((props (or (voxmacs--action action) (user-error "no action %s" action)))
        (dest-spec (plist-get spec :destination)))
    (cond
     ((plist-get props :redirect)
      (pcase-let ((`(,redirected . ,command) (funcall (plist-get props :redirect) spec)))
        (voxmacs--run-action redirected command)))
     ((and (plist-get props :accepts-text) (voxmacs--text-of spec))
      (let ((content (voxmacs--text-of spec))
            (dests (if dest-spec (voxmacs--pieces dest-spec) (voxmacs--here))))
        (voxmacs--edit (lambda () (voxmacs--put content (plist-get spec :position) dests))
                       (mapcar #'cursorfree-buffer dests))))
     ((voxmacs--store dest-spec)
      (funcall (plist-get (voxmacs--store dest-spec) :write) (voxmacs--joined (voxmacs--pieces spec)) dest-spec)
      (when-let* ((after (plist-get props :after-store)))
        (voxmacs--run-action after (voxmacs--without spec '(:destination :position)))))
     ((or (voxmacs--store spec) (voxmacs--store dest-spec))
      (user-error "%s is not in a buffer" (plist-get (if (voxmacs--store spec) spec dest-spec) :mark)))
     (t (voxmacs--run-targets action props spec)))))

(defun voxmacs--run-targets (action props spec)
  (let* ((spec (voxmacs--infer-its (funcall (or (plist-get props :spec) #'identity) spec)))
         (targets (voxmacs--pieces spec))
         (dest-spec (plist-get spec :destination))
         (dest (and dest-spec (voxmacs--pieces dest-spec))))
    (cond
     ((and (null targets) (plist-get props :on-nothing))
      (funcall (plist-get props :on-nothing))
      nil)
     ((or (null targets) (and dest-spec (null dest)))
      (user-error "nothing to %s" action))
     ((and (plist-get props :needs-content)
           (seq-some (lambda (tg) (and (not (voxmacs-scopes-prop tg :position))
                                       (not (voxmacs-scopes-line-p (voxmacs-scopes-prop tg :scope)))
                                       (let ((r (voxmacs--region tg))) (= (car r) (cdr r)))))
                     targets))
      (user-error "nothing to %s here" action))
     ((and (plist-get props :cursor) (cdr (delete-dups (mapcar #'cursorfree-buffer targets))))
      (user-error "%s" "cursors can't span buffers"))
     ((when-let* ((check (plist-get props :check)))
        (when-let* ((why (funcall check targets))) (user-error "%s" why))))
     ((plist-get props :direct)
      (funcall (plist-get props :function) targets)
      nil)
     (t
      (pcase-let* ((`(,targets . ,flash)
                    (if-let* ((prepare (plist-get props :prepare)))
                        (funcall prepare targets)
                      (cons targets (and (plist-get props :flash) (mapcar #'voxmacs--region targets)))))
                   (context (list :position (plist-get spec :position)
                                  :dests (or dest (when-let* ((f (plist-get props :default-dests))) (funcall f)))
                                  :name (plist-get spec :name)
                                  :snippet (plist-get spec :snippet)
                                  :formatter (plist-get spec :formatter))))
        (voxmacs--edit (lambda () (voxmacs--act-on props targets context))
                       (mapcar #'cursorfree-buffer (append targets (plist-get context :dests)))
                       flash))))))

(defun voxmacs--markers (region)
  "Markers around REGION that grow with text inserted at its end."
  (cons (copy-marker (car region)) (copy-marker (cdr region) t)))

(defvar voxmacs--named nil
  "What the running action passed to `voxmacs-that'.")

(defun voxmacs-that (regions)
  "Have \"that\" name REGIONS, marker pairs, after the running action
instead of its targets.  Return REGIONS."
  (setq voxmacs--named regions))

(defun voxmacs--act-on (props sources context)
  "Call the action with PROPS on SOURCES with CONTEXT, the plist of its
keywords.  Return markers around each region \"that\" names afterwards."
  (let ((that (mapcar (lambda (s) (voxmacs--markers (voxmacs--region s))) sources))
        (context (if (plist-get props :here) (append (list :here (voxmacs--here)) context) context)))
    (when (plist-get props :cursor)
      (push-mark nil t)
      (when (bound-and-true-p multiple-cursors-mode) (multiple-cursors-mode 0))
      (voxmacs--focus (cursorfree-buffer (car sources)))
      (when (bound-and-true-p multiple-cursors-mode) (multiple-cursors-mode 0)))
    (when (plist-get props :source)
      (setq voxmacs--source (mapcar (lambda (s) (voxmacs--markers (voxmacs--region s))) sources)))
    (let ((voxmacs--named nil))
      (apply (plist-get props :function) sources context)
      (or voxmacs--named that))))

(defun voxmacs--focus (buffer)
  "Select a window showing BUFFER and make it current."
  (unless (eq buffer (window-buffer))
    (if-let* ((window (get-buffer-window buffer)))
        (select-window window)
      (switch-to-buffer buffer)))
  (set-buffer buffer))

(defun voxmacs--put (content position dests)
  "Put CONTENT at each of DESTS, replacing it or POSITION \"after\" or
\"before\" it.  Return markers around each copy."
  (mapcar
   (lambda (dest)
     (let* ((dest (voxmacs-scopes-with-separator dest))
            (dest-region (cursorfree-content-region dest))
            (at (copy-marker (if (equal position "after") (cdr dest-region) (car dest-region))))
            (end (copy-marker at t)))
       (pcase position
         ("after" (cursorfree-put-after dest content))
         ("before" (cursorfree-put-before dest content))
         (_ (cursorfree-put dest content)))
       (with-current-buffer (marker-buffer at)
         (if (equal position "after")
             (cons (copy-marker (- end (length content))) end)
           (cons at (copy-marker (+ at (length content)) t))))))
   dests))

;;;; For the user's phony rules

;; As Cursorless's public Talon API: the rules `voxmacs-target' and
;; `voxmacs-destination' say targets, and these functions act on their
;; values.  All a user's command does is one voice command.

(phony-defun voxmacs-destination ((position voxmacs-position) (target voxmacs-target))
  "Where `voxmacs-insert' puts text: \"to\" a target, replacing it, or
\"before\" or \"after\" it."
  :module voxmacs :interactive nil
  (list :position position :target target))

(defun voxmacs--user-pieces (target)
  "The pieces the `voxmacs-target' value TARGET names, or refuse."
  (let ((spec (voxmacs--infer-its (voxmacs-reader-target target))))
    (when (voxmacs--store spec) (user-error "%s is not in a buffer" (plist-get spec :mark)))
    (or (voxmacs--pieces spec) (user-error "nothing there"))))

(defun voxmacs-regions (target)
  "The regions TARGET, a `voxmacs-target' value, names: a list of (BEG
. END), one per target, so \"air and bomb\" is two."
  (mapcar #'voxmacs--region (voxmacs--user-pieces target)))

(defun voxmacs-get-text-list (target)
  "The text of each target TARGET, a `voxmacs-target' value, names."
  (mapcar #'cursorfree-get (voxmacs--user-pieces target)))

(defun voxmacs-get-text (target)
  "The text TARGET, a `voxmacs-target' value, names, several targets
joined as \"copy\" joins them."
  (voxmacs--joined (voxmacs--user-pieces target)))

(defun voxmacs-command (action target)
  "Run the voxmacs ACTION, named as `voxmacs-define-action' names it
\(\"chuck\"), on TARGET, a `voxmacs-target' value."
  (voxmacs--run-action action (voxmacs-reader-target target)))

(defun voxmacs-insert (destination text)
  "Put TEXT at DESTINATION, a `voxmacs-destination' value."
  (let ((dests (voxmacs--user-pieces (plist-get destination :target))))
    (voxmacs--edit (lambda () (voxmacs--put text (plist-get destination :position) dests))
                   (mapcar #'cursorfree-buffer dests))))

(defun voxmacs-reformat (target formatter)
  "Reformat what TARGET, a `voxmacs-target' value, names with FORMATTER,
a word of the formatter slot (\"snake\")."
  (voxmacs--run-action "format" (append (voxmacs-reader-target target)
                                        (list :formatter formatter))))

(provide 'voxmacs-act)
;;; voxmacs-act.el ends here
