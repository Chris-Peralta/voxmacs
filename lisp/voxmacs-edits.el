;;; voxmacs-edits.el --- The actions voice commands name -*- lexical-binding: t -*-

;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:

;; Every action a command can name, each defined once with
;; `voxmacs-define-action', and the helpers they share.

;;; Code:

(require 'cl-lib)
(require 'cursorfree-core)
(require 'multiple-cursors)
(require 'voxmacs-compat)
(require 'voxmacs-actions)
(require 'voxmacs-commands)
(require 'voxmacs-dictate)
(require 'voxmacs-scopes)
(require 'voxmacs-snippets)

(declare-function eglot-code-action-extract "eglot")
(declare-function eglot-managed-p "eglot")
(declare-function eglot-code-action-quickfix "eglot")
(declare-function eglot-find-typeDefinition "eglot")
(declare-function eglot-rename "eglot")
(declare-function ffap-file-at-point "ffap")
(declare-function org-open-at-point "org")

;;;; Selecting and placing cursors

(voxmacs-define-action "take" (sources)
  "Select the targets, or put a cursor at each position."
  :cursor t :needs-content t :on-nothing #'deactivate-mark
  (let ((target (voxmacs--parallel sources)))
    (if (seq-every-p (lambda (s) (voxmacs-scopes-prop s :position)) sources)
        (progn (deactivate-mark)
               (cursorfree-on-content-region-cursor-effect target (lambda (r) (goto-char (car r)))))
      (cursorfree-select target)
      (activate-mark)
      (setq deactivate-mark nil))))

(defun voxmacs--cursor-at (sources side)
  "Put a cursor at the start or, with SIDE `end', the end of each of SOURCES."
  (deactivate-mark)
  (cursorfree-on-content-region-cursor-effect (voxmacs--parallel sources)
    (lambda (r) (goto-char (if (eq side 'end) (cdr r) (car r))))))

(voxmacs-define-action "front" (sources)
  "Put a cursor before each target."
  :cursor t
  (voxmacs--cursor-at sources 'start))

(voxmacs-define-action "post" (sources)
  "Put a cursor after each target."
  :cursor t
  (voxmacs--cursor-at sources 'end))

(voxmacs-define-action "change" (sources)
  "Delete the targets, leaving a cursor in each place."
  :cursor t :flash t
  (deactivate-mark)
  (cursorfree-change (voxmacs--parallel sources)))

(defun voxmacs--open-line-at (region above)
  (funcall (if above #'cursorfree-drink #'cursorfree-pour) (cursorfree-make-target region))
  (when (derived-mode-p 'prog-mode) (indent-according-to-mode)))

(defun voxmacs--new-instance (sources before)
  "Start an instance of each source's scope BEFORE or after it, with a
cursor where it goes, or open a line for a source with no scope or a
line."
  (deactivate-mark)
  (let ((separators
         (mapcar (lambda (s)
                   (let ((r (voxmacs--region s))
                         (scope (voxmacs-scopes-prop s :scope)))
                     (cons (car r)
                           (unless (or (not scope) (voxmacs-scopes-line-p scope))
                             (with-current-buffer (marker-buffer (car r))
                               (voxmacs-scopes-separator scope r))))))
                 sources)))
    (cursorfree-on-content-region-cursor-effect (voxmacs--parallel sources)
      (lambda (r)
        (let ((separator (cdr (seq-find (lambda (e) (and (eq (marker-buffer (car e)) (current-buffer))
                                                         (= (car e) (car r))))
                                        separators))))
          (cond ((not separator) (voxmacs--open-line-at r before))
                (before (goto-char (car r)) (save-excursion (insert separator)))
                (t (goto-char (cdr r)) (insert separator)))))))
  (voxmacs-that (list (voxmacs--markers (cons (point) (point))))))

(voxmacs-define-action "drink" (sources)
  "Start a new instance of each target's scope before it, or open a line
above a target with no scope."
  :cursor t
  (voxmacs--new-instance sources t))

(voxmacs-define-action "pour" (sources)
  "Start a new instance of each target's scope after it, or open a line
below a target with no scope."
  :cursor t
  (voxmacs--new-instance sources nil))

(defun voxmacs--extend (sources here side)
  "Select HERE, the cursors before, and SOURCES, or with SIDE `start' or
`end' a cursor there."
  (let ((new (mapcar (lambda (s)
                       (let ((r (voxmacs--region s)))
                         (pcase side
                           ('start (cons (car r) (car r)))
                           ('end (cons (cdr r) (cdr r)))
                           (_ r))))
                     sources)))
    (cursorfree-select (voxmacs--parallel
                        (mapcar #'cursorfree-make-target
                                (sort (append (mapcar #'voxmacs--region here) new) #'car-less-than-car))))
    (activate-mark)
    (setq deactivate-mark nil)))

(defun voxmacs--same-buffer (targets)
  (unless (eq (cursorfree-buffer (car targets)) (current-buffer))
    "cursors can't span buffers"))

(voxmacs-define-action "extend" (sources &key here)
  "Select the targets too (Cursorless \"append\")."
  :cursor t :here t :check #'voxmacs--same-buffer
  (voxmacs--extend sources here nil))

(voxmacs-define-action "extend front" (sources &key here)
  "Add a cursor before each target."
  :cursor t :here t :check #'voxmacs--same-buffer
  (voxmacs--extend sources here 'start))

(voxmacs-define-action "extend post" (sources &key here)
  "Add a cursor after each target."
  :cursor t :here t :check #'voxmacs--same-buffer
  (voxmacs--extend sources here 'end))

(voxmacs-define-action "place" (sources)
  "Limit the next \"every instance\" to the targets, or start \"next
instance\" after them (Cursorless \"from\")."
  :direct t
  (setq voxmacs-scopes-instance-reference (mapcar #'voxmacs--region sources)))

;;;; Removing, copying and moving

(defun voxmacs--chuck-targets (targets)
  "TARGETS as what deleting them removes, and the regions to flash."
  (let* ((just (seq-filter #'voxmacs--exact-removal-p targets))
         (regions (voxmacs--merge
                   (mapcar (lambda (tg) (voxmacs-scopes-removal (voxmacs-scopes-prop tg :scope) (voxmacs--region tg)))
                           (seq-remove #'voxmacs--exact-removal-p targets))))
         (exact (mapcar (lambda (tg) (voxmacs-scopes-removal (voxmacs-scopes-prop tg :scope) (voxmacs--region tg)))
                        just)))
    (cons (append (mapcar #'cursorfree-make-target regions)
                  (mapcar (lambda (r) (cursorfree-make-target r :deletion-region r)) exact))
          (append regions exact))))

(voxmacs-define-action "chuck" (sources)
  "Delete the targets and the space around them."
  :needs-content t :prepare #'voxmacs--chuck-targets
  (save-excursion (cursorfree-delete (voxmacs--parallel sources))))

(voxmacs-define-action "bring" (sources &key position dests)
  "Copy the targets to the cursor, or POSITION the destinations."
  :needs-content t :source t :accepts-text t
  (voxmacs-that (voxmacs--put (voxmacs--joined sources) position (or dests (voxmacs--here)))))

(voxmacs-define-action "move" (sources &key position dests)
  "Bring the targets, then delete them."
  :needs-content t :source t :flash t :accepts-text t :after-store "chuck"
  (voxmacs-that (voxmacs--put (voxmacs--joined sources) position (or dests (voxmacs--here))))
  (save-excursion (cursorfree-delete (voxmacs--parallel sources))))

(voxmacs-define-action "swap" (sources &key dests)
  "Exchange the targets with the destination."
  :needs-content t :source t
  (voxmacs-that (list (voxmacs--markers (voxmacs--region (car dests)))))
  (cursorfree-swap (voxmacs--parallel sources) (car dests)))

(voxmacs-define-action "clone" (sources)
  "Copy each target after itself."
  :needs-content t :source t
  (voxmacs-that (mapcan (lambda (s) (voxmacs--put (cursorfree-get s) "after" (list s))) sources)))

(voxmacs-define-action "clone up" (sources)
  "Copy each target before itself."
  (voxmacs-that (mapcan (lambda (s) (voxmacs--put (cursorfree-get s) "before" (list s))) sources)))

(voxmacs-define-action "copy" (_sources)
  "Copy the targets to the kill ring."
  :redirect (lambda (spec) (cons "bring" (append spec '(:position "to" :destination (:modifiers nil :mark "clip"))))))

(voxmacs-define-action "carve" (_sources)
  "Kill the targets."
  :redirect (lambda (spec) (cons "move" (append spec '(:position "to" :destination (:modifiers nil :mark "clip"))))))

(voxmacs-define-action "paste" (_sources)
  "Bring the last kill to or beside the target."
  :redirect (lambda (spec)
              (cons "bring" (list :modifiers nil :mark "clip" :position (plist-get spec :position)
                                  :destination (voxmacs--without spec '(:position))))))

(voxmacs-define-action "give" (sources)
  "Drop the selection and the cursors on the targets (Cursorless \"give\")."
  (voxmacs--give sources))

;;;; Lines

(voxmacs-define-action "comment" (sources)
  "Comment or uncomment the targets' lines."
  :check (lambda (targets)
           (when (seq-some (lambda (tg) (not (buffer-local-value 'comment-start (cursorfree-buffer tg)))) targets)
             "no comment syntax here"))
  (voxmacs--on-lines sources #'comment-or-uncomment-region))

(voxmacs-define-action "indent" (sources)
  "Shift the targets' lines right by `standard-indent'."
  :cursorless '("indent, dedent" "the editor's indent size" "`standard-indent` columns (four unless your mode sets it)")
  (voxmacs--on-lines sources (lambda (beg end) (indent-rigidly beg end standard-indent))))

(voxmacs-define-action "dedent" (sources)
  "Shift the targets' lines left by `standard-indent'."
  (voxmacs--on-lines sources (lambda (beg end) (indent-rigidly beg end (- standard-indent)))))

(voxmacs-define-action "join" (sources)
  "Join each target's lines, or its line with the next."
  (voxmacs--each sources (lambda (r)
                           (if (voxmacs--one-line-p r)
                               (save-excursion (goto-char (car r)) (join-line t))
                             (join-line nil (car r) (cdr r))))))

(voxmacs-define-action "break" (sources)
  "Start a new line at each target."
  (voxmacs--each sources (lambda (r) (save-excursion (goto-char (car r)) (delete-horizontal-space t))))
  (cursorfree-break (voxmacs--parallel sources)))

(voxmacs-define-action "drop" (sources)
  "Insert a blank line above each target."
  (mapc #'cursorfree-drop sources))

(voxmacs-define-action "float" (sources)
  "Insert a blank line below each target."
  (mapc #'cursorfree-float sources))

(voxmacs-define-action "puff" (sources)
  "Insert a blank line above and below each target."
  (mapc #'cursorfree-puff sources))

(voxmacs-define-action "drag up" (sources)
  "Move the targets' lines up one line (Talon)."
  :cursorless '("drag up, drag down" "(Talon) move the line at the cursor" "also take a target: \"drag up air past bomb\"")
  (voxmacs-that (voxmacs--each sources (lambda (r) (voxmacs--drag r t)))))

(voxmacs-define-action "drag down" (sources)
  "Move the targets' lines down one line (Talon)."
  (voxmacs-that (voxmacs--each sources (lambda (r) (voxmacs--drag r nil)))))

;;;; Rewriting text

(voxmacs-define-action "wrap" (sources &key name snippet)
  "Put the delimiters NAME, or spaces for \"void\", around the targets, or
wrap them in the snippet SNIPPET."
  (if snippet
      (voxmacs--snippet-wrap sources snippet)
    (let ((d (if (equal name "void") '(" " . " ") (voxmacs-scopes-delimiters name))))
      (voxmacs-that (voxmacs--each sources (lambda (r) (voxmacs--wrap r d)))))))

(defun voxmacs--code-wrap (sources name typed)
  "Wrap each of SOURCES in the (BEFORE . AFTER) TYPED gives at its start,
or refuse when it gives a string, as the code NAME types alone."
  (voxmacs-that (voxmacs--each sources
                               (lambda (r)
                                 (let ((d (save-excursion (goto-char (car r)) (funcall typed))))
                                   (unless (consp d) (user-error "\"%s\" wraps nothing" name))
                                   (voxmacs--wrap r d))))))

(voxmacs-define-action "funk wrap" (sources &key name)
  "Wrap the targets in a call of the common function NAME in their
language, as \"print(x)\"."
  :cursorless '(nil "(Talon) wraps the selection" "wraps a target")
  (voxmacs--code-wrap sources name (lambda () (voxmacs-code-formatted :call :functions name))))

(voxmacs-define-action "anno wrap" (sources &key name)
  "Wrap the targets in the macro or annotation NAME of their language, as
\"vec![x]\" in Rust."
  :cursorless '(nil "(Talon) wraps the selection" "wraps a target")
  (voxmacs--code-wrap sources name (lambda () (voxmacs-code-value :annotations name))))

(voxmacs-define-action "snip" (sources &key snippet position here)
  "Insert the snippet SNIPPET at the cursor, or in place of the targets
after \"to\", or after or before them."
  :cursorless '(nil "inserts the editor's snippet" "a snippet of `voxmacs-snippet-functions', yasnippet's by default")
  :here t
  (dolist (source (if position sources here))
    (pcase-let ((`(,beg . ,end) (voxmacs--region source)))
      (with-current-buffer (marker-buffer beg)
        (pcase position
          ("after" (goto-char end))
          ("before" (goto-char beg))
          (_ (delete-region beg end) (goto-char beg)))
        (voxmacs-snippets-insert snippet nil)))))

(defun voxmacs--snippet-wrap (sources snippet)
  "Wrap each of SOURCES in the snippet SNIPPET."
  (dolist (source sources)
    (pcase-let ((`(,beg . ,end) (voxmacs--region source)))
      (with-current-buffer (marker-buffer beg)
        (let ((text (buffer-substring beg end)))
          (delete-region beg end)
          (goto-char beg)
          (voxmacs-snippets-insert snippet text))))))

(voxmacs-define-action "snip make" (sources)
  "Start a new snippet holding the targets' text."
  :direct t
  (voxmacs-snippets--call :make (voxmacs--joined sources)))

(voxmacs-define-action "repack" (sources &key name)
  "Replace the delimiters around the targets with NAME's."
  :spec #'voxmacs--with-pair
  (let ((d (if (equal name "void") '(" " . " ") (voxmacs-scopes-delimiters name))))
    (voxmacs-that (voxmacs--each sources (lambda (r) (voxmacs--wrap r d t))))))

(voxmacs-define-action "call" (sources &key dests)
  "Wrap the destinations, or the selection, as a call to the targets."
  :default-dests #'voxmacs--here
  (let ((d (cons (concat (voxmacs--joined sources) "(") ")")))
    (voxmacs-that (voxmacs--each dests (lambda (r) (voxmacs--wrap r d))))))

(voxmacs-define-action "format" (sources &key formatter)
  "Rewrite the targets as FORMATTER says."
  (voxmacs--replace-each sources (lambda (s) (voxmacs--reformat-text formatter s))))

(voxmacs-define-action "increment" (sources)
  "Add one to each number in the targets."
  :cursorless '("increment, decrement" "a number target" "every whole number in the target")
  (voxmacs--replace-each sources (lambda (s) (voxmacs--step s 1))))

(voxmacs-define-action "decrement" (sources)
  "Take one from each number in the targets."
  (voxmacs--replace-each sources (lambda (s) (voxmacs--step s -1))))

(defcustom voxmacs-homophones
  '(("accept" "except") ("ad" "add") ("affect" "effect") ("aisle" "isle")
    ("allowed" "aloud") ("ate" "eight") ("bare" "bear") ("be" "bee") ("beat" "beet")
    ("berry" "bury") ("billed" "build") ("blew" "blue") ("board" "bored") ("brake" "break")
    ("bread" "bred") ("buy" "by" "bye") ("cell" "sell") ("cent" "scent" "sent")
    ("cereal" "serial") ("chews" "choose") ("cite" "sight" "site") ("coarse" "course")
    ("complement" "compliment") ("council" "counsel") ("creak" "creek") ("dear" "deer")
    ("die" "dye") ("dew" "do" "due") ("fair" "fare") ("feat" "feet") ("find" "fined")
    ("flew" "flu" "flue") ("flour" "flower") ("for" "four" "fore") ("forth" "fourth")
    ("great" "grate") ("groan" "grown") ("guessed" "guest") ("hair" "hare") ("hall" "haul")
    ("heal" "heel") ("hear" "here") ("heard" "herd") ("higher" "hire") ("hole" "whole")
    ("hour" "our") ("in" "inn") ("its" "it's") ("knew" "new") ("knight" "night")
    ("knot" "not") ("know" "no") ("knows" "nose") ("lead" "led") ("lessen" "lesson")
    ("loan" "lone") ("made" "maid") ("mail" "male") ("main" "mane") ("meat" "meet")
    ("might" "mite") ("mind" "mined") ("miner" "minor") ("missed" "mist") ("one" "won")
    ("pail" "pale") ("pain" "pane") ("pair" "pare" "pear") ("passed" "past")
    ("peace" "piece") ("peak" "peek" "pique") ("plain" "plane") ("pole" "poll")
    ("pray" "prey") ("principal" "principle") ("rain" "reign" "rein") ("raise" "rays")
    ("rap" "wrap") ("read" "reed") ("real" "reel") ("right" "write" "rite") ("ring" "wring")
    ("road" "rode" "rowed") ("role" "roll") ("root" "route") ("rose" "rows")
    ("sail" "sale") ("scene" "seen") ("sea" "see") ("seam" "seem") ("sew" "so" "sow")
    ("shone" "shown") ("sole" "soul") ("some" "sum") ("son" "sun") ("stair" "stare")
    ("stake" "steak") ("stationary" "stationery") ("steal" "steel") ("suite" "sweet")
    ("tail" "tale") ("taught" "taut") ("tea" "tee") ("their" "there" "they're")
    ("threw" "through") ("throne" "thrown") ("tide" "tied") ("to" "too" "two")
    ("toe" "tow") ("vain" "vane" "vein") ("wade" "weighed") ("waist" "waste")
    ("wait" "weight") ("war" "wore") ("warn" "worn") ("way" "weigh" "whey")
    ("weak" "week") ("wear" "where") ("weather" "whether") ("which" "witch")
    ("whose" "who's") ("wood" "would") ("your" "you're"))
  "Groups of words said alike, for \"phones\", which replaces a word with
the next of its group."
  :type '(repeat (repeat string))
  :group 'voxmacs)

(defun voxmacs--next-homophone (word)
  "The word after WORD in its group of `voxmacs-homophones', cased as
WORD is, or WORD."
  (let* ((case-fold-search nil)
         (group (seq-find (lambda (g) (member-ignore-case word g)) voxmacs-homophones))
         (next (and group (nth (% (1+ (seq-position group (downcase word) #'string-equal-ignore-case))
                                  (length group))
                               group))))
    (cond ((not next) word)
          ((and (cdr (string-to-list word)) (equal word (upcase word)))
           (upcase next))
          ((string-match-p "\\`[[:upper:]]" word) (concat (upcase (substring next 0 1)) (substring next 1)))
          (t next))))

(voxmacs-define-action "phones" (sources)
  "Replace each word of the targets that has a homophone with the next one."
  :cursorless '("phones" "the next homophone of a word, from a long list, or a picker" "every word of the target that has one changes, from a short list in `voxmacs-homophones'")
  (voxmacs--replace-each
   sources
   (lambda (s)
     (let ((out (replace-regexp-in-string "[[:alpha:]']+" #'voxmacs--next-homophone s t t)))
       (if (equal out s) (user-error "No homophone in \"%s\"" s) out)))))

(voxmacs-define-action "arrange" (sources)
  "Sort the targets, or one target's lines (Cursorless \"sort\")."
  :cursorless '("arrange, shuffle, reverse" "reorder several targets" "also reorder the lines of a single target: \"arrange air past bomb\"")
  (voxmacs-that (voxmacs--permute sources 'arrange)))

(voxmacs-define-action "shuffle" (sources)
  "Shuffle the targets, or one target's lines."
  (voxmacs-that (voxmacs--permute sources 'shuffle)))

(voxmacs-define-action "reverse" (sources)
  "Reverse the targets, or one target's lines."
  (voxmacs-that (voxmacs--permute sources 'reverse)))

;;;; Helpers

(defun voxmacs--with-pair (spec)
  "SPEC, or each item of its list, as the pair around it, unless it
already names a pair or string scope."
  (if-let* ((items (plist-get spec :items)))
      (plist-put (copy-sequence spec) :items (mapcar #'voxmacs--with-pair items))
    (let ((m (car (plist-get spec :modifiers))))
      (if (and (equal (plist-get m :type) "containing") (voxmacs-scopes-delimited-p (plist-get m :scope)))
          spec
        (plist-put (copy-sequence spec) :modifiers
                   (cons '(:type "containing" :scope "pair") (plist-get spec :modifiers)))))))

(defun voxmacs--exact-removal-p (target)
  "Whether deleting TARGET removes only its text: with \"just\", for a
blank line, or for delimiters stuck to the text before them, as in
\"call(x)\"."
  (or (voxmacs-scopes-prop target :just)
      (and (voxmacs-scopes-line-p (voxmacs-scopes-prop target :scope))
           (with-current-buffer (cursorfree-buffer target)
             (let ((r (voxmacs-scopes-region target)))
               (string-blank-p (buffer-substring (car r) (cdr r))))))
      (and (let ((scope (voxmacs-scopes-prop target :scope)))
             (or (voxmacs-scopes-delimited-p scope) (equal scope "call")))
           (with-current-buffer (cursorfree-buffer target)
             (let ((c (char-before (car (voxmacs-scopes-region target)))))
               (and c (not (memq c '(?\s ?\t ?\n)))))))))

(defun voxmacs--merge (regions)
  "REGIONS, marker pairs, in order per buffer, joining those that overlap
or have only whitespace between them, so that they are removed as one."
  (mapcan (lambda (buffer)
            (with-current-buffer buffer
              (voxmacs--merge-1 (seq-filter (lambda (r) (eq (marker-buffer (car r)) buffer)) regions))))
          (delete-dups (mapcar (lambda (r) (marker-buffer (car r))) regions))))

(defun voxmacs--merge-1 (regions)
  (let (out)
    (dolist (r (sort (copy-sequence regions) #'car-less-than-car) (nreverse out))
      (if (and out (or (<= (car r) (cdar out))
                       (string-blank-p (buffer-substring (cdar out) (car r)))))
          (setcdr (car out) (max (cdr r) (cdar out)))
        (push (cons (car r) (cdr r)) out)))))


(defun voxmacs--each (sources f)
  "Call F with the region of each of SOURCES, last first, in its buffer.
Return what F returns, in order."
  (nreverse (mapcar (lambda (s)
                      (with-current-buffer (cursorfree-buffer s)
                        (funcall f (voxmacs--region s))))
                    (reverse sources))))

(defun voxmacs--line-span (r)
  "Markers at the start of the first line and the end of the last line
REGION R touches.  A region ending at a line start ends on the line
before."
  (save-excursion
    (let ((beg (progn (goto-char (car r)) (line-beginning-position))))
      (goto-char (cdr r))
      (when (and (bolp) (> (point) beg)) (backward-char))
      (cons (copy-marker beg) (copy-marker (line-end-position) t)))))

(defun voxmacs--one-line-p (r)
  (let ((lines (voxmacs--line-span r)))
    (not (string-search "\n" (buffer-substring (car lines) (cdr lines))))))

(defun voxmacs--on-lines (sources f)
  "Call F with the start and end of the lines each of SOURCES touches."
  (voxmacs--each sources (lambda (r) (let ((lines (voxmacs--line-span r))) (funcall f (car lines) (cdr lines))))))

(defun voxmacs--give (sources)
  "Drop the selection and the cursors inside SOURCES."
  (voxmacs--each sources
                 (lambda (r)
                   (when (and (region-active-p) (< (region-beginning) (cdr r)) (> (region-end) (car r)))
                     (deactivate-mark))
                   (when (bound-and-true-p multiple-cursors-mode)
                     (voxmacs-compat-remove-fake-cursors (car r) (cdr r))
                     (when (= (mc/num-cursors) 1) (multiple-cursors-mode 0))))))

(defun voxmacs--wrap (r delimiters &optional repack)
  "Put DELIMITERS, (OPEN . CLOSE), around region R, in place of the pair
or string delimiters R has with REPACK.  Point at an empty R ends up
inside.  Return markers around the result."
  (let* ((inner (if repack (voxmacs-scopes-interior r) r))
         (beg (copy-marker (car r)))
         (end (copy-marker (cdr r) t))
         (inside (and (= (car inner) (cdr inner)) (= (point) (car inner)))))
    (when (and repack (= (car inner) (car r))) (user-error "No delimiters to repack"))
    (save-excursion
      (goto-char (cdr inner))
      (delete-region (cdr inner) end)
      (insert (cdr delimiters))
      (goto-char beg)
      (delete-region beg (car inner))
      (insert (car delimiters)))
    (when inside (goto-char (+ beg (length (car delimiters)))))
    (cons beg end)))

(defun voxmacs--replace (r text)
  "Replace region R with TEXT, keeping markers in unchanged parts.
Return markers around it."
  (let ((beg (copy-marker (car r))))
    (replace-region-contents (car r) (cdr r) (lambda () text))
    (cons beg (copy-marker (+ beg (length text)) t))))

(defun voxmacs--replace-each (sources f)
  "Replace the text of each of SOURCES with F called on it, and have
\"that\" name the results."
  (voxmacs-that (voxmacs--each sources (lambda (r) (voxmacs--replace r (funcall f (buffer-substring-no-properties (car r) (cdr r))))))))

(defun voxmacs--reformat-text (formatter text)
  (pcase formatter
    ("unformat" (voxmacs-dictate-unformat text))
    ("capital" (upcase-initials text))
    (_ (voxmacs-dictate-format formatter (voxmacs-dictate-unformat text)))))

(defun voxmacs--step (text n)
  "TEXT with N added to each whole number in it.  A minus sign counts
only when no word character comes before it, and digits after a decimal
point are left alone: \"n-1\" steps 1, \"1.5\" steps 1."
  (let ((pos 0) (out nil) found)
    (while (string-match "-?[0-9]+" text pos)
      (let ((beg (match-beginning 0))
            (end (match-end 0)))
        (when (and (eq (aref text beg) ?-) (> beg 0)
                   (string-match-p "[[:word:]]" (string (aref text (1- beg)))))
          (setq beg (1+ beg)))
        (push (substring text pos beg) out)
        (push (if (and (> beg 1) (eq (aref text (1- beg)) ?.)
                       (string-match-p "[0-9]" (string (aref text (- beg 2)))))
                  (substring text beg end)
                (setq found t)
                (number-to-string (+ n (string-to-number (substring text beg end)))))
              out)
        (setq pos end)))
    (unless found (user-error "No number there"))
    (apply #'concat (nreverse (cons (substring text pos) out)))))

(defun voxmacs--shuffle (list)
  (let ((v (vconcat list)))
    (cl-loop for i from (1- (length v)) downto 1
             do (cl-rotatef (aref v i) (aref v (random (1+ i)))))
    (append v nil)))

(defun voxmacs--permute (sources action)
  "Arrange (sort), shuffle or reverse, as ACTION says, the texts of SOURCES in
buffer order, or the lines of a single one.  Return markers around each."
  (if (cdr sources)
      (let* ((ordered (sort (copy-sequence sources)
                            (lambda (a b)
                              (let ((ba (buffer-name (cursorfree-buffer a))) (bb (buffer-name (cursorfree-buffer b))))
                                (if (equal ba bb) (< (car (voxmacs--region a)) (car (voxmacs--region b)))
                                  (string< ba bb))))))
             (texts (mapcar #'cursorfree-get ordered)))
        (cl-mapcar (lambda (s text) (with-current-buffer (cursorfree-buffer s) (voxmacs--replace (voxmacs--region s) text)))
                   ordered (pcase action
                             ('arrange (sort texts #'string<))
                             ('reverse (reverse texts))
                             (_ (voxmacs--shuffle texts)))))
    (voxmacs--each sources
                   (lambda (r)
                     (let ((lines (voxmacs--line-span r)))
                       (pcase action
                         ('arrange (sort-lines nil (car lines) (cdr lines)))
                         ('reverse (reverse-region (car lines) (cdr lines)))
                         (_ (voxmacs--replace lines (string-join (voxmacs--shuffle
                                                                  (split-string (buffer-substring
                                                                                 (car lines) (cdr lines))
                                                                                "\n"))
                                                                 "\n"))))
                       lines)))))

(defun voxmacs--drag (r up)
  "Move the lines region R touches one line UP or down, by moving the
line next to them, so markers in them stay.  Point moves with them if
it is on them.  Return markers around them."
  (let* ((lines (voxmacs--line-span r))
         (beg (marker-position (car lines)))
         (end (marker-position (cdr lines)))
         (pt (point))
         (start
          (if up
              (let ((above (save-excursion (goto-char beg) (forward-line -1) (point))))
                (when (= above beg) (user-error "Nothing above to drag past"))
                (let ((line (buffer-substring above (1- beg))))
                  (delete-region above beg)
                  (goto-char (- end (- beg above)))
                  (insert "\n" line)
                  above))
            (when (= end (point-max)) (user-error "Nothing below to drag past"))
            (let ((line (buffer-substring (1+ end) (save-excursion (goto-char (1+ end)) (line-end-position)))))
              (delete-region end (+ end 1 (length line)))
              (goto-char beg)
              (insert-before-markers line "\n")
              (+ beg (length line) 1)))))
    (goto-char (if (<= beg pt end) (+ start (- pt beg)) pt))
    (cons (copy-marker start) (copy-marker (+ start (- end beg)) t))))

;;;; Emacs commands at a target

(defun voxmacs--call-at (command sources &optional stay edits)
  "From the command loop, select each of SOURCES in turn and call COMMAND
interactively there, with the prefix argument typed before the voice
command; then put the cursor back, or with STAY leave it and push the
mark where it was.  With EDITS, what COMMAND changes is one voice
command for \"scratch that\"."
  (let ((regions (mapcar #'voxmacs--region sources))
        (arg current-prefix-arg))
    (voxmacs-commands-call
     (lambda ()
       (funcall
        (if edits #'voxmacs--record-changes #'funcall)
        (lambda ()
          (let ((window (selected-window))
                (pt (point-marker))
                (mk (and (mark t) (copy-marker (mark t))))
                (active (region-active-p)))
            (pcase-dolist (`(,beg . ,end) regions)
              (voxmacs--focus (marker-buffer beg))
              (goto-char beg)
              (if (= beg end) (deactivate-mark) (push-mark end t t))
              (let ((current-prefix-arg arg))
                (voxmacs-commands-interactively command)))
            (if stay
                (with-current-buffer (marker-buffer pt)
                  (deactivate-mark)
                  (push-mark pt t))
              (when (window-live-p window) (select-window window))
              (with-current-buffer (marker-buffer pt)
                (goto-char pt)
                (when mk (set-marker (mark-marker) mk))
                (if active (activate-mark) (deactivate-mark)))))))))))

(defun voxmacs--register-command-actions (table entries)
  "Register ENTRIES, as `voxmacs-custom-actions' describes them, for TABLE."
  (voxmacs--register-table table 'voxmacs--actions (mapcar (lambda (e) (append e '(:direct t))) entries)
                           (lambda (command options)
                             (lambda (sources &rest _)
                               (voxmacs--call-at command sources (plist-get options :stay) (plist-get options :edits))))
                           "Call `%s' at the targets."))

(defun voxmacs-define-actions (table entries &rest options)
  "Make each of ENTRIES, as `voxmacs-custom-actions' describes them, an
action that calls an Emacs command at its targets.  They replace what
TABLE, a symbol, defined before.  With :when CONDITION they are heard
only while CONDITION holds, as for `voxmacs-define-commands'."
  (voxmacs--register-command-actions table entries)
  (setf (alist-get table voxmacs--action-conditions) (plist-get options :when))
  (voxmacs--update-slots))

(defcustom voxmacs-custom-actions nil
  "Actions that call an Emacs command at a target, as Cursorless's custom
actions: entries (SPOKEN COMMAND . OPTIONS).  \"SPOKEN <target>\"
selects the target, calls COMMAND interactively and puts the cursor
back.  The option :stay t leaves the cursor at the target, :check FN
refuses when FN of the targets gives a reason, and :edits t makes what
the command changes one voice command for \"scratch that\".  SPOKEN must not
already mean something.  For example, (\"push down\" xref-find-references)
or (\"visit\" xref-find-definitions :stay t)."
  :type '(alist :key-type (string :tag "Spoken")
                :value-type (cons (function :tag "Command") (plist :tag "Options")))
  :group 'voxmacs
  :initialize #'custom-initialize-reset
  :set (lambda (symbol value)
         (set-default symbol value)
         (voxmacs-define-actions 'custom-actions value)))

;;;; View

(defun voxmacs--scroll-to (sources line)
  "Scroll the window showing the first of SOURCES so that it starts at
screen LINE, as `recenter' counts."
  (let* ((beg (car (voxmacs--region (car sources))))
         (buffer (marker-buffer beg)))
    (with-selected-window (or (get-buffer-window buffer) (progn (voxmacs--focus buffer) (selected-window)))
      (save-excursion (goto-char beg) (recenter line)))))

(voxmacs-define-action "crown" (sources)
  "Scroll the target to the top of its window."
  :direct t
  (voxmacs--scroll-to sources 0))

(voxmacs-define-action "center" (sources)
  "Scroll the target to the middle of its window."
  :direct t
  (voxmacs--scroll-to sources nil))

(voxmacs-define-action "bottom" (sources)
  "Scroll the target to the bottom of its window."
  :direct t
  (voxmacs--scroll-to sources -1))

(voxmacs-define-action "collapse" (sources)
  "Hide the targets' lines after their first, with an ellipsis."
  :cursorless '("collapse, unfold" "the editor's code folding" "hide the target's lines after its first, wherever it is; \"unfold\" shows the folds on the target's lines")
  :direct t
  (let ((folds (seq-keep (lambda (s)
                           (pcase-let ((`(,beg . ,end) (voxmacs--region s)))
                             (with-current-buffer (marker-buffer beg)
                               (save-excursion
                                 (goto-char beg)
                                 (let ((eol (line-end-position)))
                                   (when (< eol end) (list (current-buffer) eol end)))))))
                         sources)))
    (unless folds (user-error "nothing to collapse on one line"))
    (pcase-dolist (`(,buffer ,beg ,end) folds)
      (with-current-buffer buffer
        (add-to-invisibility-spec '(voxmacs-fold . t))
        (let ((ov (make-overlay beg end nil t)))
          (overlay-put ov 'voxmacs-fold t)
          (overlay-put ov 'invisible 'voxmacs-fold)
          (overlay-put ov 'evaporate t)
          (overlay-put ov 'isearch-open-invisible #'delete-overlay))))))

(voxmacs-define-action "unfold" (sources)
  "Show the folds on the targets' lines."
  :direct t
  (dolist (s sources)
    (pcase-let ((`(,beg . ,end) (voxmacs--region s)))
      (with-current-buffer (marker-buffer beg)
        (let ((from (save-excursion (goto-char beg) (line-beginning-position)))
              (to (save-excursion (goto-char end) (min (point-max) (1+ (line-end-position))))))
          (dolist (ov (overlays-in from to))
            (when (overlay-get ov 'voxmacs-fold) (delete-overlay ov))))))))

(voxmacs-define-action "flash" (sources)
  "Highlight the targets for a second."
  :direct t
  (let ((overlays (voxmacs--highlight (mapcar #'voxmacs--region sources) 'voxmacs-flash)))
    (run-at-time 1 nil #'mapc #'delete-overlay overlays)))

(defface voxmacs-highlight '((t :inherit highlight)) "Targets \"highlight\" marked." :group 'voxmacs)

(defvar voxmacs--highlights nil
  "Overlays of the last \"highlight\".")

(voxmacs-define-action "highlight" (sources)
  "Highlight the targets until the next \"highlight\"; highlighting the
same targets again clears them."
  :cursorless '(nil "" "stays until the next \"highlight\"; highlighting the same targets again clears it")
  :direct t
  (let ((same (equal (mapcar (lambda (s) (pcase-let ((`(,beg . ,end) (voxmacs--region s)))
                                           (list (marker-buffer beg) (marker-position beg) (marker-position end))))
                             sources)
                     (mapcar (lambda (ov) (list (overlay-buffer ov) (overlay-start ov) (overlay-end ov)))
                             voxmacs--highlights))))
    (mapc #'delete-overlay voxmacs--highlights)
    (setq voxmacs--highlights (unless same (voxmacs--highlight (mapcar #'voxmacs--region sources) 'voxmacs-highlight)))))

(defun voxmacs-follow ()
  "Open what is at point: a button, an Org link, a URL or a file name,
or else the definition of the symbol."
  (interactive)
  (require 'ffap)
  (cond ((button-at (point)) (push-button))
        ((derived-mode-p 'org-mode) (org-open-at-point))
        ((thing-at-point 'url) (browse-url (thing-at-point 'url)))
        ((ffap-file-at-point) (find-file (ffap-file-at-point)))
        (t (call-interactively #'xref-find-definitions))))

(voxmacs-define-action "scout" (sources)
  "Search the buffer for the target's text from the cursor, with isearch."
  :cursorless '("scout, scout all" "the editor's find in file and find in files" "isearch from the cursor; the project with `project-find-regexp`")
  :direct t :needs-content t
  (let ((text (cursorfree-get (car sources))))
    (voxmacs-commands-call (lambda () (isearch-forward nil t) (isearch-yank-string text)))))

(voxmacs-define-action "scout all" (sources)
  "Search the project for the target's text."
  :direct t :needs-content t
  (let ((text (cursorfree-get (car sources))))
    (voxmacs-commands-call (lambda () (project-find-regexp (regexp-quote text))))))

;;;; Language server

(defun voxmacs--eglot-check (command)
  "A check refusing COMMAND where eglot manages no buffer of the targets,
unless another command is remapped in its place there, as lsp-mode's."
  (lambda (targets)
    (unless (seq-every-p (lambda (tg)
                           (with-current-buffer (cursorfree-buffer tg)
                             (or (and (fboundp 'eglot-managed-p) (eglot-managed-p))
                                 (command-remapping command))))
                         targets)
      "needs a language server (eglot)")))

(defun voxmacs-hover ()
  "Show the documentation of the symbol at point in its own buffer."
  (interactive)
  (eldoc-print-current-symbol-info t)
  (eldoc-doc-buffer t))

(defun voxmacs-tidy-region (beg end)
  "Indent the region in code, or fill it in prose."
  (interactive "r")
  (if (derived-mode-p 'prog-mode) (indent-region beg end) (fill-region beg end)))

(defun voxmacs-fuse-region (beg end)
  "Remove the whitespace in the region."
  (interactive "r")
  (save-excursion
    (goto-char beg)
    (let ((end (copy-marker end)))
      (while (re-search-forward "[[:space:]\n]+" end t)
        (replace-match "")))))

(defconst voxmacs--command-actions
  `(("follow" voxmacs-follow :stay t
     :cursorless (nil "opens the link" "also buttons, Org links and file names, and otherwise goes to the definition"))
    ("define" xref-find-definitions :stay t)
    ("reference" xref-find-references :stay t)
    ("hover" voxmacs-hover :stay t :cursorless (nil "a popup" "eldoc's documentation buffer"))
    ("type deaf" eglot-find-typeDefinition :stay t :check ,(voxmacs--eglot-check 'eglot-find-typeDefinition)
     :cursorless ("type deaf, relabel, quick fix, extract" "the editor's language server" "need eglot"))
    ("relabel" eglot-rename :edits t :check ,(voxmacs--eglot-check 'eglot-rename))
    ("quick fix" eglot-code-action-quickfix :edits t :check ,(voxmacs--eglot-check 'eglot-code-action-quickfix))
    ("extract" eglot-code-action-extract :edits t :check ,(voxmacs--eglot-check 'eglot-code-action-extract))
    ("narrow" narrow-to-region)
    ("tidy" voxmacs-tidy-region :edits t)
    ("fuse" voxmacs-fuse-region :edits t)
    ("break point" voxmacs-break-point
     :cursorless (nil "toggles a breakpoint" "sets one, with gud or edebug; \"clear break point\" removes it"))
    ("clear break point" voxmacs-clear-break-point))
  "The actions that call an Emacs command at the targets, as entries of
`voxmacs-custom-actions'.")

(voxmacs--register-command-actions 'command-actions voxmacs--command-actions)

(provide 'voxmacs-edits)
;;; voxmacs-edits.el ends here
