;;; voxmacs-scopes.el --- Spoken scopes -*- lexical-binding: t -*-

;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:

;; A scope names a kind of region: prose ones (char, token, line,
;; sentence, paired delimiters...) work anywhere, code ones use
;; tree-sitter when the buffer has a parser, with syntax-table fallbacks
;; for some.  Each scope has a containing instance around a region, a
;; list of instances in a region, and an iteration region, where "every"
;; and ordinals look for instances when the target does not bound them.
;; Targets carry the scope that made them in their properties, so that
;; deleting or "inside" can use it.

;;; Code:

(require 'cl-lib)
(require 'thingatpt)
(require 'treesit)
(require 'cursorfree-core)
(require 'voxmacs-grammar)
(require 'voxmacs-languages)
(require 'voxmacs-markup)

(defconst voxmacs-scopes--instance-limit 5000
  "Most instances listed in one region, so a huge buffer cannot stall.")

;;;; Targets

(defun voxmacs-scopes-target (region &rest props)
  "Cursorfree target on REGION in this buffer, with PROPS as properties.
PROPS may hold :scope, which also sets how neighbors brought before or
after are separated, :explicit for a target whose bounds came from a
modifier, and :just for one deleted and joined without inference."
  (let* ((scope (plist-get props :scope))
         (between (if (plist-get props :just) ""
                    (pcase (voxmacs-scopes--separation scope)
                      ('line (save-excursion
                               (goto-char (car region))
                               (concat "\n" (make-string (current-indentation) ?\s))))
                      ('paragraph "\n\n")
                      ('list ", ")
                      ('none "")
                      (_ " ")))))
    (cursorfree-make-target region
                            :deletion-region (when (plist-get props :just) region)
                            :pre-insertion-string between :post-insertion-string between
                            :properties props)))

(defun voxmacs-scopes-prop (target prop)
  (plist-get (cursorfree-region-properties target) prop))

(defun voxmacs-scopes-region (target)
  "TARGET's content region as positions (BEG . END)."
  (let ((r (cursorfree-region-content-region target)))
    (cons (marker-position (car r)) (marker-position (cdr r)))))

(defun voxmacs-scopes--separation (scope)
  (pcase scope
    ((or "char" "sub") 'none)
    ((or "line" "full line" "statement" "branch" "if state") 'line)
    ((or "block" "short block" "funk" "class" "code cell") 'paragraph)
    ((guard (member scope voxmacs-markup--latex-levels)) 'paragraph)
    ((or "element" "environment") 'line)
    ((or "tags" "start tag" "end tag") 'none)
    ((or "arg" "item") 'list)
    ("params" 'none)
    ("file" 'line)))

;;;; Prose scopes

(defun voxmacs-scopes--symbol-char-p (c)
  (and c (memq (char-syntax c) '(?w ?_))))

(defun voxmacs-scopes--token (pos)
  "The word or symbol at POS, or the single character there.  Between
tokens, the one before POS wins, then the one after."
  (save-excursion
    (goto-char pos)
    (cond
     ((voxmacs-scopes--symbol-char-p (char-after))
      (cons (progn (skip-syntax-backward "w_") (point)) (progn (skip-syntax-forward "w_") (point))))
     ((voxmacs-scopes--symbol-char-p (char-before))
      (cons (progn (skip-syntax-backward "w_") (point)) pos))
     ((and (char-after) (not (memq (char-after) '(?\s ?\t ?\n))))
      (cons pos (1+ pos)))
     ((and (char-before) (not (memq (char-before) '(?\s ?\t ?\n))))
      (cons (1- pos) pos))
     ((progn (skip-chars-forward " \t\n") (not (eobp)))
      (voxmacs-scopes--token (point))))))

(defun voxmacs-scopes--subwords (token)
  "Regions of the camelCase, snake_case and digit parts of TOKEN."
  (let ((case-fold-search nil) out)
    (save-excursion
      (goto-char (car token))
      (while (< (point) (cdr token))
        (let ((start (point)))
          (cond
           ((looking-at "[[:upper:]][[:lower:]]+\\|[[:lower:]]+\\|[[:digit:]]+")
            (goto-char (min (match-end 0) (cdr token))))
           ((looking-at "[[:upper:]]+")
            (goto-char (min (match-end 0) (cdr token)))
            (when (and (> (- (point) start) 1) (looking-at "[[:lower:]]")) (backward-char)))
           (t (forward-char) (setq start nil)))
          (when start (push (cons start (point)) out)))))
    (nreverse out)))

(defun voxmacs-scopes--sub (pos)
  (when-let* ((token (voxmacs-scopes--token pos))
              (subs (voxmacs-scopes--subwords token)))
    (or (seq-find (lambda (s) (and (<= (car s) pos) (< pos (cdr s)))) subs)
        (seq-find (lambda (s) (= (cdr s) pos)) subs)
        (car subs))))

(defun voxmacs-scopes--char (pos)
  (cond ((< pos (point-max)) (cons pos (1+ pos)))
        ((> pos (point-min)) (cons (1- pos) pos))))

(defun voxmacs-scopes--sentence (pos)
  (let ((sentence-end-double-space nil))
    (voxmacs-scopes--sentence-1 pos)))

(defun voxmacs-scopes--sentence-1 (pos)
  (save-excursion
    (goto-char pos)
    (let ((end (progn (forward-sentence) (point))))
      (cons (progn (backward-sentence) (point)) end))))

(defun voxmacs-scopes--paint (pos)
  (save-excursion
    (goto-char pos)
    (when (and (looking-at "[ \t\n]") (not (looking-back "[^ \t\n]" (1- (point)))))
      (skip-chars-forward " \t\n"))
    (cons (progn (skip-chars-backward "^ \t\n") (point)) (progn (skip-chars-forward "^ \t\n") (point)))))

(defun voxmacs-scopes--link (pos)
  (save-excursion (goto-char pos) (bounds-of-thing-at-point 'url)))

(defun voxmacs-scopes--full-line (beg end)
  (save-excursion
    (cons (progn (goto-char beg) (line-beginning-position))
          (progn (goto-char (if (and (> end beg) (save-excursion (goto-char end) (bolp))) (1- end) end))
                 (line-end-position)))))

(defun voxmacs-scopes--trim (region)
  (save-excursion
    (let ((end (progn (goto-char (cdr region)) (skip-chars-backward " \t\n" (car region)) (point))))
      (cons (progn (goto-char (car region)) (skip-chars-forward " \t\n" end) (point)) end))))

(defun voxmacs-scopes--bounded (scope beg end)
  "The SCOPE around BEG to END, cut to the inside of the smallest pair
around them, as Cursorless's short block and short paint."
  (when-let* ((r (voxmacs-scopes-containing scope beg end)))
    (if-let* ((pair (voxmacs-scopes--pair "pair" beg end))
              (inside (voxmacs-scopes-interior pair))
              ((or (< (car r) (car inside)) (> (cdr r) (cdr inside)))))
        (voxmacs-scopes--trim (cons (max (car r) (car inside)) (min (cdr r) (cdr inside))))
      r)))

(defun voxmacs-scopes--occurrences (text region)
  "Regions of TEXT in REGION, as whole symbols when TEXT starts and ends
with symbol characters."
  (let ((re (if (string-match-p "\\`\\(\\sw\\|\\s_\\).*\\(\\sw\\|\\s_\\)\\'" text)
                (concat "\\_<" (regexp-quote text) "\\_>")
              (regexp-quote text)))
        (case-fold-search nil)
        out)
    (unless (string-empty-p text)
      (save-excursion
        (goto-char (car region))
        (while (and (re-search-forward re (cdr region) t)
                    (< (length out) voxmacs-scopes--instance-limit))
          (push (cons (match-beginning 0) (match-end 0)) out))))
    (nreverse out)))

(defun voxmacs-scopes--cursorfree (fn region)
  "REGION widened by cursorfree's FN, such as `cursorfree-line'."
  (voxmacs-scopes-region (funcall fn (cursorfree-make-target region))))

;;;; Paired delimiters

(defconst voxmacs-scopes--delimiters
  '(("round" ?\( ?\)) ("box" ?\[ ?\]) ("curly" ?{ ?}) ("diamond" ?< ?>)
    ("quad" ?\" ?\") ("twin" ?' ?') ("skis" ?` ?`))
  "Paired delimiter scopes: name, opening and closing character.")

(defconst voxmacs-scopes--escaped-delimiters
  '(("escaped round" "\\(" "\\)") ("escaped box" "\\[" "\\]")
    ("escaped quad" "\\\"" "\\\"") ("escaped twin" "\\'" "\\'"))
  "Escaped delimiter scopes: name, opening and closing string.  \"pair\"
does not include them.")

(defun voxmacs-scopes-delimiters (scope)
  "The opening and closing strings (OPEN . CLOSE) of delimiter SCOPE."
  (if-let* ((plain (assoc scope voxmacs-scopes--delimiters)))
      (cons (string (nth 1 plain)) (string (nth 2 plain)))
    (let ((escaped (assoc scope voxmacs-scopes--escaped-delimiters)))
      (cons (nth 1 escaped) (nth 2 escaped)))))

(defun voxmacs-scopes-line-p (scope)
  "Whether SCOPE is a line, which may be empty."
  (member scope '("line" "full line")))

(defun voxmacs-scopes-delimited-p (scope)
  "Whether SCOPE is a pair of delimiters or a string."
  (or (member scope '("pair" "string"))
      (assoc scope voxmacs-scopes--delimiters)
      (assoc scope voxmacs-scopes--escaped-delimiters)))

(defconst voxmacs-scopes--scan-limit 100000
  "Characters scanned around a target for its delimiters.")

(defun voxmacs-scopes--match-forward (open close from)
  "Position after the CLOSE matching the OPEN at FROM, or nil."
  (save-excursion
    (goto-char (1+ from))
    (let ((depth 0) (limit (min (point-max) (+ from voxmacs-scopes--scan-limit))) found)
      (while (and (not found) (< (point) limit))
        (let ((c (char-after)))
          (cond ((eq c close) (if (= depth 0) (setq found (1+ (point))) (setq depth (1- depth))))
                ((eq c open) (setq depth (1+ depth)))))
        (forward-char))
      found)))

(defun voxmacs-scopes--bracket (open close beg end)
  "Smallest OPEN...CLOSE pair containing BEG to END, as (START . END)."
  (save-excursion
    (let ((pos (if (eq (char-after beg) open) beg (1- beg)))
          (limit (max (point-min) (- beg voxmacs-scopes--scan-limit)))
          (depth 0) found)
      (while (and (not found) (>= pos limit))
        (let ((c (char-after pos)))
          (cond ((and (eq c close) (< pos beg)) (setq depth (1+ depth)))
                ((eq c open)
                 (if (> depth 0)
                     (setq depth (1- depth))
                   (let ((close-end (voxmacs-scopes--match-forward open close pos)))
                     (when (and close-end (>= close-end end))
                       (setq found (cons pos close-end)))))))
          (setq pos (1- pos))))
      found)))

(defun voxmacs-scopes--escaped-bracket (open close beg end)
  "Smallest OPEN...CLOSE pair of strings containing BEG to END."
  (save-excursion
    (let ((re (regexp-opt (list open close)))
          (limit (max (point-min) (- beg voxmacs-scopes--scan-limit)))
          (depth 0) found)
      (goto-char beg)
      (when (looking-at (regexp-quote open)) (goto-char (match-end 0)))
      (while (and (not found) (re-search-backward re limit t))
        (cond ((equal (match-string 0) close) (setq depth (1+ depth)))
              ((> depth 0) (setq depth (1- depth)))
              (t (let ((close-end (voxmacs-scopes--escaped-match-forward re close (match-end 0))))
                   (when (and close-end (>= close-end end))
                     (setq found (cons (point) close-end)))))))
      found)))

(defun voxmacs-scopes--escaped-match-forward (re close from)
  "Position after the CLOSE matching an opening string that ends at FROM,
or nil."
  (save-excursion
    (goto-char from)
    (let ((limit (min (point-max) (+ from voxmacs-scopes--scan-limit))) (depth 0) found)
      (while (and (not found) (re-search-forward re limit t))
        (cond ((not (equal (match-string 0) close)) (setq depth (1+ depth)))
              ((> depth 0) (setq depth (1- depth)))
              (t (setq found (point)))))
      found)))

(defun voxmacs-scopes--quotes (quote beg end)
  "Smallest QUOTE...QUOTE pair containing BEG to END, on BEG's line.
QUOTE is a string.  Quotes on the line pair up from its start, and three
of a one-character QUOTE in a row are one delimiter, as in Python."
  (save-excursion
    (goto-char beg)
    (let ((line-end (line-end-position)) (pos (line-beginning-position)) found)
      (while (and (not found) (< pos line-end))
        (let ((open (save-excursion (goto-char pos) (search-forward quote line-end t))))
          (if (null open) (setq pos line-end)
            (let* ((triple (and (= (length quote) 1)
                                (equal (buffer-substring-no-properties open (min line-end (+ open 2)))
                                       (concat quote quote))))
                   (q (if triple (concat quote quote quote) quote))
                   (open (if triple (+ open 2) open))
                   (close (save-excursion (goto-char open) (search-forward q line-end t))))
              (if (null close) (setq pos line-end)
                (when (and (<= (- open (length q)) beg) (>= close end))
                  (setq found (cons (- open (length q)) close)))
                (setq pos close))))))
      found)))

(defun voxmacs-scopes--pair (kind beg end)
  "Smallest pair of KIND (a delimiter name or \"pair\" for any)
containing BEG to END."
  (if-let* ((escaped (assoc kind voxmacs-scopes--escaped-delimiters)))
      (pcase-let ((`(,_ ,open ,close) escaped))
        (if (equal open close)
            (voxmacs-scopes--quotes open beg end)
          (voxmacs-scopes--escaped-bracket open close beg end)))
    (let ((pairs (delq nil
                       (mapcar (pcase-lambda (`(,name ,open ,close))
                                 (when (member kind (list name "pair"))
                                   (if (eq open close)
                                       (voxmacs-scopes--quotes (string open) beg end)
                                     (voxmacs-scopes--bracket open close beg end))))
                               voxmacs-scopes--delimiters))))
      (car (sort pairs (lambda (a b) (< (- (cdr a) (car a)) (- (cdr b) (car b)))))))))

(defun voxmacs-scopes-char-pair (char beg end)
  "Smallest pair delimited by CHAR containing BEG to END: a bracket and
its partner, or two of CHAR on BEG's line."
  (if-let* ((pair (seq-find (lambda (d) (and (memq char (cdr d)) (not (eq (nth 1 d) (nth 2 d)))))
                            voxmacs-scopes--delimiters)))
      (voxmacs-scopes--bracket (nth 1 pair) (nth 2 pair) beg end)
    (voxmacs-scopes--quotes (string char) beg end)))

(defun voxmacs-scopes--pair-instances (kind beg end)
  "Outermost pairs of KIND inside BEG to END."
  (let ((opens (if-let* ((escaped (assoc kind voxmacs-scopes--escaped-delimiters)))
                    (list (nth 1 escaped))
                  (mapcan (pcase-lambda (`(,name ,open ,_))
                            (when (member kind (list name "pair")) (list (string open))))
                          voxmacs-scopes--delimiters)))
        out)
    (save-excursion
      (goto-char beg)
      (while (re-search-forward (regexp-opt opens) end t)
        (let* ((open-beg (match-beginning 0)) (open-end (match-end 0))
               (pair (voxmacs-scopes--pair kind open-beg open-end)))
          (if (and pair (= (car pair) open-beg) (<= (cdr pair) end))
              (progn (push pair out) (goto-char (cdr pair)))
            (goto-char open-end)))))
    (nreverse out)))

(defun voxmacs-scopes-interior (region)
  "The inside of the pair or string REGION, without its delimiters."
  (save-excursion
    (goto-char (car region))
    (if (looking-at "[[:alpha:]]*\\(\"\"\"\\|'''\\|\\\\?[\"'`([{<]\\)")
        (let ((open (match-string 1)) (start (match-end 0)))
          (cons start (max start (- (cdr region) (length open)))))
      (cons (1+ (car region)) (max (1+ (car region)) (1- (cdr region)))))))

;;;; Code scopes

(defconst voxmacs-scopes--markup-parsers '(markdown markdown-inline)
  "Tree-sitter languages that parse prose, whose code blocks are found
as in Org instead.")

(defun voxmacs-scopes--treesit-p ()
  "Whether a parser for code runs in this buffer."
  (and (fboundp 'treesit-parser-list)
       (seq-some (lambda (p) (not (memq (treesit-parser-language p) voxmacs-scopes--markup-parsers)))
                 (treesit-parser-list))))

(defconst voxmacs-scopes--argument-parents
  "\\`\\(argument_list\\|arguments\\|formal_parameters\\|parameters\\|parameter_list\\|call_arguments\\|lambda_parameters\\)\\'"
  "Tree-sitter node types whose children are arguments or parameters.")

(defconst voxmacs-scopes--collection-types
  "\\`\\(list\\|array\\|array_expression\\|list_literal\\|array_literal\\|tuple\\|set\\|dictionary\\|object\\|hash\\|map\\|map_literal\\|table_constructor\\|literal_value\\)\\'")

(defconst voxmacs-scopes--node-types
  `(("statement" . "\\(statement\\|declaration\\)\\'")
    ("class" . "\\`\\(class\\|class_definition\\|class_declaration\\|class_specifier\\|struct_specifier\\|struct_item\\|interface_declaration\\|enum_declaration\\|enum_item\\|impl_item\\|trait_item\\|object_declaration\\|module\\)\\'")
    ("call" . "\\`\\(call\\|call_expression\\|function_call\\|method_invocation\\|invocation_expression\\|method_call\\|function_call_expression\\|macro_invocation\\)\\'")
    ("comment" . "comment\\'")
    ("string" . "\\`\\(string\\|string_literal\\|interpreted_string_literal\\|raw_string_literal\\|template_string\\|char_literal\\)\\'")
    ("lambda" . "\\`\\(lambda\\|lambda_expression\\|arrow_function\\|function_expression\\|closure_expression\\|anonymous_function\\|func_literal\\)\\'")
    ("list" . "\\`\\(list\\|array\\|array_expression\\|list_literal\\|array_literal\\|tuple\\)\\'")
    ("map" . "\\`\\(dictionary\\|object\\|hash\\|map\\|map_literal\\|table_constructor\\)\\'")
    ("type" . "\\(\\`\\|_\\)type\\(_identifier\\|_annotation\\)?\\'")
    ("identifier" . "identifier\\'")
    ("if state" . "\\`if_\\(statement\\|expression\\)\\'")
    ("regex" . "\\`\\(regex\\|regex_literal\\|regular_expression\\)\\'")
    ("unit" . "\\`unit\\'")
    ("selector" . "\\`selectors\\'")
    ("attribute" . "\\`\\(attribute\\|jsx_attribute\\|attribute_item\\)\\'"))
  "Tree-sitter node types of the code scopes that are whole nodes.")

(defconst voxmacs-scopes--fields
  '(("key" . ("key")) ("value" . ("value" "right")) ("name" . ("name" "left"))
    ("condition" . ("condition")))
  "Code scopes that are the named field of an enclosing node.")

(defconst voxmacs-scopes--clause-types
  "\\`\\(elif_clause\\|else_clause\\|except_clause\\|finally_clause\\|case_clause\\|switch_case\\|switch_default\\|catch_clause\\|match_arm\\|expression_case\\|type_case\\|default_case\\|communication_case\\)\\'"
  "Tree-sitter node types that are one branch of a conditional.")

(defconst voxmacs-scopes--branching-types
  "\\`\\(if_statement\\|if_expression\\|try_statement\\|switch_statement\\|switch_expression\\|match_statement\\|match_expression\\|expression_switch_statement\\|type_switch_statement\\|select_statement\\)\\'"
  "Tree-sitter node types made of branches.")

(defun voxmacs-scopes--is (scope node)
  (when-let* ((pred (voxmacs-scopes--node-predicate scope))) (funcall pred node)))

(defun voxmacs-scopes--part (scope node)
  "The child of NODE that is its SCOPE, such as a function's name."
  (pcase scope
    ("funk name" (and (voxmacs-scopes--is "funk" node) (treesit-node-child-by-field-name node "name")))
    ("class name" (and (voxmacs-scopes--is "class" node) (treesit-node-child-by-field-name node "name")))
    ("invoke" (and (voxmacs-scopes--is "call" node) (treesit-node-child-by-field-name node "function")))
    ("params" (and (seq-some (lambda (s) (voxmacs-scopes--is s node)) '("call" "funk" "lambda"))
                     (seq-find (lambda (c) (string-match-p voxmacs-scopes--argument-parents (treesit-node-type c)))
                               (treesit-node-children node t))))))

(defun voxmacs-scopes--part-containing (scope beg end)
  "The SCOPE part of the nearest node around BEG to END that has one."
  (let ((node (treesit-node-on beg (max beg end))) found)
    (while (and node (not found))
      (setq found (voxmacs-scopes--part scope node)
            node (treesit-node-parent node)))
    (when found (voxmacs-scopes--node-region found))))

(defun voxmacs-scopes--branches (node)
  "Regions of the branches of NODE: the head of an if or try, through its
body, then each clause, not counting nested conditionals."
  (let ((head (when (string-match-p "\\`\\(if\\|try\\)_" (treesit-node-type node))
                (when-let* ((body (or (treesit-node-child-by-field-name node "consequence")
                                      (treesit-node-child-by-field-name node "body"))))
                  (cons (treesit-node-start node) (treesit-node-end body)))))
        out)
    (cl-labels ((walk (n)
                  (dolist (c (treesit-node-children n t))
                    (cond ((string-match-p voxmacs-scopes--clause-types (treesit-node-type c))
                           (push (voxmacs-scopes--node-region c) out))
                          ((not (string-match-p voxmacs-scopes--branching-types (treesit-node-type c)))
                           (walk c))))))
      (walk node))
    (if head (cons head (nreverse out)) (nreverse out))))

(defun voxmacs-scopes--branch-containing (beg end)
  (let ((node (treesit-node-on beg (max beg end))) found)
    (while (and node (not found))
      (setq found (seq-find (lambda (b) (and (<= (car b) beg) (>= (cdr b) end)))
                            (when (string-match-p voxmacs-scopes--branching-types (treesit-node-type node))
                              (voxmacs-scopes--branches node)))
            node (treesit-node-parent node)))
    found))

(defun voxmacs-scopes--node-predicate (scope)
  "Predicate on tree-sitter nodes that are instances of SCOPE, or nil."
  (pcase scope
    ("funk" (let* ((re (if (consp treesit-defun-type-regexp) (car treesit-defun-type-regexp)
                         treesit-defun-type-regexp))
                   (defun-p (cond (re (lambda (n) (string-match-p re (treesit-node-type n))))
                                  ((and (fboundp 'treesit-thing-defined-p)
                                        (treesit-thing-defined-p 'defun (treesit-node-language (treesit-buffer-root-node))))
                                   (lambda (n) (treesit-node-match-p n 'defun t))))))
              (when defun-p
                (lambda (n) (and (funcall defun-p n) (not (voxmacs-scopes--is "class" n)))))))
    ((or "arg" "item")
     (let ((parents (if (equal scope "arg") voxmacs-scopes--argument-parents voxmacs-scopes--collection-types)))
       (lambda (n) (when-let* ((parent (treesit-node-parent n)))
                     (and (treesit-node-check n 'named)
                          (not (string-match-p "comment" (treesit-node-type n)))
                          (string-match-p parents (treesit-node-type parent)))))))
    ((or "funk name" "class name" "invoke" "params")
     (lambda (n) (when-let* ((parent (treesit-node-parent n)) (part (voxmacs-scopes--part scope parent)))
                   (treesit-node-eq part n))))
    ("branch" (lambda (n) (string-match-p voxmacs-scopes--branching-types (treesit-node-type n))))
    ((guard (assoc scope voxmacs-scopes--fields))
     (let ((fields (cdr (assoc scope voxmacs-scopes--fields))))
       (lambda (n) (member (treesit-node-field-name n) fields))))
    ((guard (assoc scope voxmacs-scopes--node-types))
     (let ((re (cdr (assoc scope voxmacs-scopes--node-types))))
       (lambda (n) (string-match-p re (treesit-node-type n)))))))

(defun voxmacs-scopes--node-region (node)
  (cons (treesit-node-start node) (treesit-node-end node)))

(defun voxmacs-scopes--treesit-containing (scope beg end)
  (when-let* ((pred (voxmacs-scopes--node-predicate scope))
              (node (treesit-parent-until (treesit-node-on beg (max beg end))
                                          (lambda (n) (and (funcall pred n)
                                                           (<= (treesit-node-start n) beg)
                                                           (>= (treesit-node-end n) end)))
                                          t)))
    (voxmacs-scopes--node-region node)))

(defun voxmacs-scopes--field-containing (scope beg end)
  "The SCOPE field of the nearest node around BEG to END that has one,
such as the name of the assignment or definition there."
  (let ((fields (cdr (assoc scope voxmacs-scopes--fields)))
        (node (treesit-node-on beg (max beg end)))
        found)
    (while (and node (not found))
      (setq found (seq-some (lambda (f) (treesit-node-child-by-field-name node f)) fields)
            node (treesit-node-parent node)))
    (when found (voxmacs-scopes--node-region found))))

(defun voxmacs-scopes--nodes (region pred)
  "Regions of the outermost nodes inside REGION that satisfy PRED."
  (let (out)
    (cl-labels ((walk (tree)
                  (pcase-dolist (`(,node . ,children) tree)
                    (let ((r (voxmacs-scopes--node-region node)))
                      (cond ((and (>= (car r) (car region)) (<= (cdr r) (cdr region))) (push r out))
                            ((and (< (car r) (cdr region)) (> (cdr r) (car region))) (walk children)))))))
      (walk (cdr (treesit-induce-sparse-tree (treesit-buffer-root-node) pred))))
    (nreverse out)))

(defun voxmacs-scopes--defun (pos)
  (save-excursion
    (goto-char pos)
    (when-let* ((bounds (bounds-of-thing-at-point 'defun)))
      (goto-char (cdr bounds))
      (skip-chars-backward " \t\n" (car bounds))
      (cons (car bounds) (point)))))

(defun voxmacs-scopes--syntax-string (pos)
  (let ((ppss (syntax-ppss pos)))
    (when (nth 3 ppss)
      (save-excursion
        (goto-char (nth 8 ppss))
        (cons (point) (progn (forward-sexp) (point)))))))

(defun voxmacs-scopes--syntax-comment (pos)
  (let ((ppss (syntax-ppss pos)))
    (when (nth 4 ppss)
      (save-excursion
        (goto-char (nth 8 ppss))
        (let ((start (point)))
          (forward-comment 1)
          (skip-chars-backward " \t\n" start)
          (cons start (point)))))))

;;;; Containing instances

(defun voxmacs-scopes--at (scope pos)
  "Instance of a position-based SCOPE at POS."
  (pcase scope
    ("char" (voxmacs-scopes--char pos))
    ("sub" (voxmacs-scopes--sub pos))
    ("token" (voxmacs-scopes--token pos))
    ("sentence" (voxmacs-scopes--sentence pos))
    ("paint" (voxmacs-scopes--paint pos))
    ("link" (voxmacs-scopes--link pos))))

(defun voxmacs-scopes--code-scope-p (scope)
  (or (equal scope "string") (member scope (cdr (assoc "codescope" (voxmacs-grammar-slots))))))

(defun voxmacs-scopes--shift (result offset)
  "RESULT, a region or a list of regions, moved by OFFSET."
  (cond ((null result) nil)
        ((numberp (car result)) (cons (+ (car result) offset) (+ (cdr result) offset)))
        (t (mapcar (lambda (r) (voxmacs-scopes--shift r offset)) result))))

(defun voxmacs-scopes--embedded (scope beg end fn)
  "FN called with BEG and END, or for a code SCOPE in code of another
language, such as an Org source block, called in a copy of that code in
its own mode, with the result moved back to this buffer's positions."
  (if-let* (((voxmacs-scopes--code-scope-p scope))
            (embedded (voxmacs-languages-embedded beg)))
      (let ((offset (- (car embedded) (point-min)))
            (lo (car embedded)) (hi (nth 1 embedded)))
        (voxmacs-scopes--shift
         (with-current-buffer (voxmacs-languages-buffer embedded)
           (funcall fn (- (max lo (min beg hi)) offset) (- (max lo (min end hi)) offset)))
         offset))
    (funcall fn beg end)))

(defun voxmacs-scopes-containing (scope beg end)
  "Region of the instance of SCOPE containing BEG to END, or nil."
  (voxmacs-scopes--embedded scope beg end (lambda (b e) (voxmacs-scopes--containing-1 scope b e))))

(defvar voxmacs-scopes-glyph nil
  "The character the glyph scope matches.")

(defun voxmacs-scopes--glyph (beg)
  "The glyph at BEG, else the nearest one."
  (let* ((c (or voxmacs-scopes-glyph (user-error "No character for glyph")))
         (re (regexp-quote (string c))))
    (if (eq (char-after beg) c)
        (cons beg (1+ beg))
      (save-excursion
        (let ((after (progn (goto-char beg) (and (re-search-forward re nil t) (match-beginning 0))))
              (before (progn (goto-char beg) (and (re-search-backward re nil t) (point)))))
          (when-let* ((at (if (and after before) (if (< (- after beg) (- beg before)) after before)
                            (or after before))))
            (cons at (1+ at))))))))

(defun voxmacs-scopes--containing-1 (scope beg end)
  (pcase scope
    ("file" (cons (point-min) (point-max)))
    ("glyph" (voxmacs-scopes--glyph beg))
    ("left paint" (save-excursion (goto-char beg) (skip-chars-backward "^ \t\n") (cons (point) end)))
    ("right paint" (save-excursion (goto-char end) (skip-chars-forward "^ \t\n") (cons beg (point))))
    ((guard (member scope voxmacs-markup-scopes)) (voxmacs-markup-containing scope beg end))
    ("line" (voxmacs-scopes--cursorfree #'cursorfree-line (cons beg end)))
    ("full line" (voxmacs-scopes--full-line beg end))
    ("short block" (voxmacs-scopes--bounded "block" beg end))
    ("short paint" (voxmacs-scopes--bounded "paint" beg end))
    ("instance" (if (< beg end) (cons beg end) (voxmacs-scopes--token beg)))
    ("block" (voxmacs-scopes--cursorfree #'cursorfree-block (cons beg end)))
    ((or "char" "sub") (voxmacs-scopes--at scope beg))
    ((or "token" "sentence" "paint" "link")
     (when-let* ((a (voxmacs-scopes--at scope beg)))
       (if (<= end (cdr a)) a
         (when-let* ((b (voxmacs-scopes--at scope (max beg (1- end)))))
           (cons (min (car a) (car b)) (max (cdr a) (cdr b)))))))
    ((guard (and (voxmacs-scopes-delimited-p scope) (not (equal scope "string"))))
     (voxmacs-scopes--pair scope beg end))
    ((and "funk" (guard (voxmacs-scopes--treesit-p)))
     (save-excursion (goto-char beg)
                     (when-let* ((node (treesit-defun-at-point))) (voxmacs-scopes--node-region node))))
    ((and (or "funk name" "class name" "invoke" "params") (guard (voxmacs-scopes--treesit-p)))
     (voxmacs-scopes--part-containing scope beg end))
    ((and "branch" (guard (voxmacs-scopes--treesit-p)))
     (voxmacs-scopes--branch-containing beg end))
    ((and (guard (assoc scope voxmacs-scopes--fields)) (guard (voxmacs-scopes--treesit-p)))
     (voxmacs-scopes--field-containing scope beg end))
    ((guard (voxmacs-scopes--treesit-p))
     (voxmacs-scopes--treesit-containing scope beg end))
    ("funk" (voxmacs-scopes--defun beg))
    ("identifier" (save-excursion (goto-char beg) (bounds-of-thing-at-point 'symbol)))
    ("arg" (save-excursion (goto-char beg) (bounds-of-thing-at-point 'sexp)))
    ("statement" (voxmacs-scopes--cursorfree #'cursorfree-line (cons beg end)))
    ("string" (or (voxmacs-scopes--syntax-string beg)
                  (voxmacs-scopes--pair "quad" beg end) (voxmacs-scopes--pair "twin" beg end)
                  (voxmacs-scopes--pair "skis" beg end)))
    ("comment" (voxmacs-scopes--syntax-comment beg))
    ("call" (voxmacs-scopes--pair "round" beg end))
    ("list" (voxmacs-scopes--pair "box" beg end))
    ("map" (voxmacs-scopes--pair "curly" beg end))
    (_ (user-error "\"%s\" needs a tree-sitter parser here" scope))))

(defun voxmacs-scopes-apply (scope target)
  "The instance of SCOPE containing TARGET.
Signal `user-error' when there is none."
  (with-current-buffer (cursorfree-buffer target)
    (let ((r (voxmacs-scopes-region target)))
      (voxmacs-scopes-target (or (voxmacs-scopes-containing scope (car r) (cdr r))
                                 (user-error "No %s there" scope))
                             :scope scope :explicit t))))

(defun voxmacs-scopes-grand (scope target)
  "The instance of SCOPE around the one containing TARGET."
  (with-current-buffer (cursorfree-buffer target)
    (let* ((inner (voxmacs-scopes-region (voxmacs-scopes-apply scope target)))
           (outer (and (> (car inner) (point-min))
                       (voxmacs-scopes-containing scope (1- (car inner)) (cdr inner)))))
      (unless (and outer (<= (car outer) (car inner)) (>= (cdr outer) (cdr inner))
                   (not (equal outer inner)))
        (user-error "No %s around that %s" scope scope))
      (voxmacs-scopes-target outer :scope scope :explicit t))))

;;;; Instances

(defun voxmacs-scopes--walk (scope beg end)
  "Instances of SCOPE from BEG to END, found by stepping over each one."
  (let (out (n 0) (last beg))
    (save-excursion
      (goto-char beg)
      (while (and (progn (skip-chars-forward (pcase scope ("arg" ", \t\n") ("char" "\n") (_ " \t\n")) end)
                         (< (point) end))
                  (< n voxmacs-scopes--instance-limit))
        (let ((r (voxmacs-scopes-containing scope (point) (point))))
          (when (and r (>= (car r) last) (<= (cdr r) end))
            (push r out)
            (setq n (1+ n) last (cdr r)))
          (goto-char (max (if r (cdr r) 0) (1+ (point)))))))
    (nreverse out)))

(defun voxmacs-scopes--instances (scope region)
  "Regions of the instances of SCOPE inside REGION, in order."
  (voxmacs-scopes--embedded scope (car region) (cdr region)
                            (lambda (b e) (voxmacs-scopes--instances-1 scope (cons b e)))))

(defun voxmacs-scopes--instances-1 (scope region)
  (pcase-let ((`(,beg . ,end) region))
    (cond
     ((equal scope "file") (list (cons (point-min) (point-max))))
     ((equal scope "glyph")
      (let (out (re (regexp-quote (string voxmacs-scopes-glyph))))
        (save-excursion
          (goto-char beg)
          (while (and (re-search-forward re end t) (< (length out) voxmacs-scopes--instance-limit))
            (push (cons (match-beginning 0) (match-end 0)) out)))
        (nreverse out)))
     ((member scope voxmacs-markup-scopes) (voxmacs-markup-instances scope region))
     ((and (equal scope "branch") (voxmacs-scopes--treesit-p))
      (seq-filter (lambda (b) (and (>= (car b) beg) (<= (cdr b) end)))
                  (mapcan (lambda (r) (voxmacs-scopes--branches (treesit-node-on (car r) (cdr r))))
                          (voxmacs-scopes--nodes region (voxmacs-scopes--node-predicate "branch")))))
     ((voxmacs-scopes-line-p scope)
      (let (out (more t))
        (save-excursion
          (goto-char beg)
          (while (and more (<= (point) end) (< (length out) voxmacs-scopes--instance-limit))
            (let* ((at (save-excursion (skip-chars-forward " \t" (line-end-position)) (point)))
                   (r (voxmacs-scopes-containing scope at at)))
              (when (and (>= (car r) beg) (<= (cdr r) end)) (push r out)))
            (setq more (and (zerop (forward-line 1)) (not (eobp))))))
        (nreverse out)))
     ((and (voxmacs-scopes-delimited-p scope) (not (equal scope "string")))
      (voxmacs-scopes--pair-instances scope beg end))
     ((and (voxmacs-scopes--treesit-p) (voxmacs-scopes--node-predicate scope))
      (voxmacs-scopes--nodes region (voxmacs-scopes--node-predicate scope)))
     ((equal scope "funk")
      (let (out)
        (save-excursion
          (goto-char end)
          (while (and (beginning-of-defun) (>= (point) beg))
            (when-let* ((f (voxmacs-scopes--defun (point))))
              (when (<= (cdr f) end) (push f out)))))
        out))
     ((equal scope "string")
      (seq-sort-by #'car #'<
                   (mapcan (lambda (k) (voxmacs-scopes--pair-instances k beg end)) '("quad" "twin" "skis"))))
     ((equal scope "comment")
      (let (out)
        (save-excursion
          (goto-char beg)
          (while (comment-search-forward end t)
            (when-let* ((c (voxmacs-scopes--syntax-comment (point))))
              (push c out)
              (goto-char (max (cdr c) (1+ (point)))))))
        (nreverse out)))
     (t (voxmacs-scopes--walk scope beg end)))))

(defun voxmacs-scopes--iteration (scope pos)
  "Region where \"every\" or an ordinal looks for SCOPE around POS."
  (voxmacs-scopes--embedded scope pos pos (lambda (p _) (voxmacs-scopes--iteration-1 scope p))))

(defun voxmacs-scopes--iteration-1 (scope pos)
  (let ((within (lambda (s) (or (ignore-errors (voxmacs-scopes-containing s pos pos))
                                (cons (point-min) (point-max))))))
    (pcase scope
      ((or "char" "sub") (or (voxmacs-scopes--token pos) (cons pos pos)))
      ((guard (member scope voxmacs-markup-scopes)) (voxmacs-markup-iteration scope pos))
      ((or "token" "link" "paint" "short paint" "left paint" "right paint") (voxmacs-scopes--cursorfree #'cursorfree-line (cons pos pos)))
      ((or "line" "full line" "sentence" "glyph") (voxmacs-scopes--cursorfree #'cursorfree-block (cons pos pos)))
      ("arg"
       (or (if (voxmacs-scopes--treesit-p)
               (when-let* ((node (treesit-parent-until
                                  (treesit-node-at pos)
                                  (lambda (n) (string-match-p voxmacs-scopes--argument-parents
                                                              (treesit-node-type n)))
                                  t)))
                 (voxmacs-scopes--node-region node))
             (when-let* ((open (nth 1 (syntax-ppss pos))))
               (cons (1+ open) (1- (scan-lists open 1 0)))))
           (user-error "No argument list there")))
      ("item"
       (or (when (voxmacs-scopes--treesit-p)
             (when-let* ((node (treesit-parent-until
                                (treesit-node-at pos)
                                (lambda (n) (string-match-p voxmacs-scopes--collection-types
                                                            (treesit-node-type n)))
                                t)))
               (voxmacs-scopes--node-region node)))
           (user-error "No list or map there")))
      ((and "statement" (guard (voxmacs-scopes--treesit-p)))
       (if-let* ((statement (treesit-parent-until (treesit-node-at pos)
                                                  (voxmacs-scopes--node-predicate "statement") t))
                 (parent (treesit-node-parent statement)))
           (voxmacs-scopes--node-region parent)
         (cons (point-min) (point-max))))
      ("statement" (voxmacs-scopes--cursorfree #'cursorfree-block (cons pos pos)))
      ((or "key" "value") (funcall within "map"))
      ((and "branch" (guard (voxmacs-scopes--treesit-p)))
       (if-let* ((node (treesit-parent-until (treesit-node-at pos) (voxmacs-scopes--node-predicate "branch") t)))
           (voxmacs-scopes--node-region node)
         (cons (point-min) (point-max))))
      ((or "name" "type" "condition" "call" "lambda" "list" "map" "identifier" "invoke" "params" "if state" "regex"
           "unit" "selector" "attribute")
       (if (ignore-errors (voxmacs-scopes-containing "funk" pos pos)) (funcall within "funk")
         (cons (point-min) (point-max))))
      (_ (cons (point-min) (point-max))))))

(defvar voxmacs-scopes-instance-reference nil
  "Marker pairs (BEG . END) that \"place <target>\" named.  The next
instance scope in their buffer lists occurrences inside them, and counts
next and previous from them.")

(defun voxmacs-scopes--take-reference ()
  "The instance reference in this buffer as one region, forgetting it."
  (when-let* ((refs (seq-filter (lambda (r) (eq (marker-buffer (car r)) (current-buffer)))
                                voxmacs-scopes-instance-reference)))
    (setq voxmacs-scopes-instance-reference nil)
    (cons (apply #'min (mapcar #'car refs)) (apply #'max (mapcar #'cdr refs)))))

(defun voxmacs-scopes--domain (scope target)
  "Where to list SCOPE for TARGET: inside it when its bounds came from a
modifier, else in the iteration region around it.  Instances of a
target's text are listed in the instance reference or the whole buffer."
  (let ((r (voxmacs-scopes-region target)))
    (cond ((equal scope "instance") (or (voxmacs-scopes--take-reference) (cons (point-min) (point-max))))
          ((voxmacs-scopes-prop target :explicit) r)
          (t (voxmacs-scopes--iteration scope (car r))))))

(defun voxmacs-scopes--list (scope target region)
  "Instances of SCOPE in REGION; for \"instance\", those of TARGET's text."
  (if (equal scope "instance")
      (let ((r (voxmacs-scopes-region (voxmacs-scopes-apply scope target))))
        (voxmacs-scopes--occurrences (buffer-substring-no-properties (car r) (cdr r)) region))
    (voxmacs-scopes--instances scope region)))

(defun voxmacs-scopes-every (scope target)
  "Targets for each SCOPE in TARGET's domain.  Signal `user-error' when
there are none."
  (with-current-buffer (cursorfree-buffer target)
    (mapcar (lambda (r) (voxmacs-scopes-target r :scope scope :explicit t))
            (or (voxmacs-scopes--list scope target (voxmacs-scopes--domain scope target))
                (user-error "No %s there" scope)))))

(defun voxmacs-scopes--counted (scope regions every)
  "Targets for REGIONS of SCOPE: one each with EVERY, else one through
all of them."
  (if every
      (mapcar (lambda (r) (voxmacs-scopes-target r :scope scope :explicit t)) regions)
    (list (voxmacs-scopes-target (cons (caar regions) (cdar (last regions))) :scope scope :explicit t))))

(defun voxmacs-scopes-ordinal (scope target index &optional count every)
  "COUNT SCOPEs (default 1) in TARGET's domain from the INDEXth, counting
from 1, or from the end when INDEX is negative.  They are one target, or
one each with EVERY."
  (with-current-buffer (cursorfree-buffer target)
    (let* ((count (or count 1))
           (all (voxmacs-scopes--list scope target (voxmacs-scopes--domain scope target)))
           (from (if (> index 0) (1- index) (+ (length all) index))))
      (unless (and (>= from 0) (<= (+ from count) (length all)))
        (user-error "No %s %s there" (if (> index 0) (format "%dth" index) "such") scope))
      (voxmacs-scopes--counted scope (seq-subseq all from (+ from count)) every))))

(defconst voxmacs-scopes--relative-window 200000
  "Characters searched on each side of a target for relative instances.")

(defun voxmacs-scopes--around (scope target)
  "(ANCHOR BEFORE AFTER OWN): the instance of SCOPE at TARGET, or TARGET's
region when there is none, the instances before it, nearest first, and
after it, and whether ANCHOR is an instance."
  (let* ((r (voxmacs-scopes-region target))
         (own (or (and (equal scope "instance") (voxmacs-scopes--take-reference))
                  (ignore-errors (voxmacs-scopes-containing scope (car r) (cdr r)))))
         (anchor (or own r))
         (embedded (and (voxmacs-scopes--code-scope-p scope) (voxmacs-languages-embedded (car anchor))))
         (all (voxmacs-scopes--list
               scope target (if embedded (cons (car embedded) (nth 1 embedded))
                              (cons (max (point-min) (- (car anchor) voxmacs-scopes--relative-window))
                                    (min (point-max) (+ (cdr anchor) voxmacs-scopes--relative-window)))))))
    (list anchor
          (reverse (seq-filter (lambda (i) (and (<= (cdr i) (car anchor)) (not (equal i anchor)))) all))
          (seq-filter (lambda (i) (and (>= (car i) (cdr anchor)) (not (equal i anchor)))) all)
          own)))

(defun voxmacs-scopes-relative (scope target offset &optional count every)
  "COUNT SCOPEs (default 1) from the OFFSETth after TARGET's instance of
it, or before it when OFFSET is negative.  They are one target, or one
each with EVERY."
  (with-current-buffer (cursorfree-buffer target)
    (pcase-let* ((count (or count 1))
                 (`(,_ ,before ,after) (voxmacs-scopes--around scope target))
                 (side (if (> offset 0) after before))
                 (found (seq-take (nthcdr (1- (abs offset)) side) count)))
      (unless (= (length found) count)
        (user-error "No %s %s there" (if (> offset 0) "next" "previous") scope))
      (voxmacs-scopes--counted scope (if (> offset 0) found (reverse found)) every))))

(defun voxmacs-scopes-count (scope target count &optional every)
  "TARGET's instance of SCOPE and the ones after it, |COUNT| in all, or
before it when COUNT is negative.  They are one target, or one each with
EVERY."
  (with-current-buffer (cursorfree-buffer target)
    (pcase-let* ((`(,anchor ,before ,after ,own) (voxmacs-scopes--around scope target))
                 (more (seq-take (if (> count 0) after before) (1- (abs count)))))
      (unless own (user-error "No %s there" scope))
      (unless (= (length more) (1- (abs count)))
        (user-error "Not %d %ss there" (abs count) scope))
      (voxmacs-scopes--counted scope (if (> count 0) (cons anchor more) (reverse (cons anchor more))) every))))

;;;; Removal

(defun voxmacs-scopes-removal (scope region)
  "REGION, markers (START . END), widened to what deleting SCOPE removes.
An argument or item takes one neighboring comma with it: the one
before, or for a first one the one after.  A blank line goes whole."
  (cond
   ((and (voxmacs-scopes-line-p scope)
         (with-current-buffer (marker-buffer (car region))
           (string-blank-p (buffer-substring (car region) (cdr region)))))
    (with-current-buffer (marker-buffer (car region))
      (save-excursion
        (goto-char (car region))
        (cons (copy-marker (line-beginning-position)) (copy-marker (min (point-max) (1+ (line-end-position))))))))
   ((not (member scope '("arg" "item")))
    region)
   (t
    (with-current-buffer (marker-buffer (car region))
      (save-excursion
        (goto-char (car region))
        (if (looking-back "[ \t]*,[ \t]*" (line-beginning-position))
            (cons (copy-marker (match-beginning 0)) (cdr region))
          (goto-char (cdr region))
          (if (looking-at "[ \t]*,[ \t]*")
              (cons (car region) (copy-marker (match-end 0)))
            region)))))))

(provide 'voxmacs-scopes)
;;; voxmacs-scopes.el ends here
