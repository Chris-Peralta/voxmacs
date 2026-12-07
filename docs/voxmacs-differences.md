# Differences from Cursorless and Talon

## Alphabet

Due to "run" and using different models, the alphabet has been changed
but you can try using the standard
[Talon alphabet](https://github.com/talonhub/community). The alphabet and
any new commands have been chosen to limit mishearings and performance.

| Letter | voxmacs | Talon |
|---|---|---|
| b | bomb | bat |
| e | elm | each |
| h | hush | harp |
| i | imp | sit |
| j | joy | jury |
| l | lamp | look |
| m | mike | made |
| n | north | near |
| o | ox | odd |
| q | queen | quench |
| r | ram | red |
| v | van | vest |
| w | web | whale |
| x | lex | plex |
| y | yard | yank |
| z | zone | zip |

## Other words

| voxmacs | Cursorless / Talon | |
|---|---|---|
| front | pre | "pre" was the action heard wrong most often |
| pascal | hammer | |
| statement | state | "if state" keeps Cursorless's word |
| params | arg list | "list" kept getting dropped |
| invoke | callee | "callee" was heard as "call" |
| code cell | cell | "cell" was heard as "sub" |
| place | from | "front" was heard as "from"; "reference" is Cursorless's word for showing references |
| force c lang | force c | "c" alone wasn't heard |
| dash | kebab | kebab kept getting heard as "say" |
| sleep now | go to sleep | |
| number | numb | "numb one" mostly wasn't heard at all |
| meta | alt | Emacs's name; "alt" was dropped more |
| pound | hash | "hash" was heard as "hush" or not at all |
| double quote | dub quote | "dub quote" was heard as "web" |
| capital | cap (dictation mode, and "format cap at") | "cap" alone was mostly not heard |
| extend, extend front, extend post | append, append pre, append post | "append" was dropped, leaving "front air" or "post air" |
| arrange | sort | "sort" was heard as "post" |
| capital that | cap that | "cap that" was heard as "tap that" |
| copy to vocabulary | copy to vocab | "vocab" was heard as "volka" |
| glim | eye (hat shape) | "eye" was dropped; cursorfree's word |
| tab open | tab new (Talon also has "tab open") | "tab new" was heard as the tab key |
| tab previous | tab last (Talon also has "tab previous") | "tab last" was heard as the tab key |
| collapse | fold | "fold" was heard as "follow" |
| relabel | rename | "rename" was heard as "bring" |
| git no stage, git restore | git unstage, git revert | "git unstage" was heard as "git stage", "git revert" as "reverse" |
| step in | step into (Talon) | "step into" was heard as "tab" |
| find, find back, find next, find last | hunt this, hunt next (Talon) | "hunt" is cursorfree's occur, and "search next" was dropped more |
| math plus, math equals | op plus, op equals (Talon) | "op" was dropped or heard as "up" |
| math floor divide | op int divide (Talon) | "int divide" was heard as "divide" |
| put else when, snip else when | put elif (Talon) | "elif" and "else if" lost the "if" |
| put asynchronous, put delete | put async, put dell (Talon) | "async" was heard as "as", "dell" as "down" |
| put type define | put type deaf (Talon, C) | "type deaf" was heard as "put deaf", Python's def |
| type slice, returns slice | type string slice (Talon, Rust) | "type" was dropped, leaving the "string" formatter |

## Behavior

| | Cursorless / Talon | voxmacs |
|---|---|---|
| dictation mode | the speech model types | needs the optional dictation model |
| punctuation in dictation | many names ("asterisk", "hash sign", "L paren"...) | comma, period, full stop, question mark, exclamation mark or point, colon, semicolon, new line, new paragraph |
| nope that, nope selection, go head, go tail | in dictation mode | "scratch that", "scratch selection", "go line start", "go line end" only |
| capitals in dictation | from what was dictated before, or the text before the cursor in some apps | from the text before the cursor, and "i" is always "I" |
| code scopes like "funk" | any language with a parser | need a tree-sitter parser, except funk, arg, statement, string, comment, call, list, map and identifier |
| symbols | several words for most symbols ("paren", "L paren", "left paren") | one each, listed in the tutorial; "-" is only "minus", since "dash" is a formatter |
| file extensions | about fifty, some for misheard words ("tot csv") | eighteen, letters spelled out ("dot c s s") |
| keys | also command, option, keypad keys, f thirteen to f twenty, menu key, print screen | control, shift, meta, super, f one to f twelve |
| repeat | a bare ordinal repeats ("third" runs it twice more) | ordinals are only Cursorless's scopes |
| several commands in one utterance | any commands, one after the other; "over" ends dictated text so another command can follow | "then" before and after any that can be a single word (a key, letter, symbol, "twice", "again"...); "over" ends dictated text only when a command that can't be one word follows, so a final "over" is typed, and never ends prose in dictation or mixed mode |
| trot, proud, leap | take one word | take any words |
| abbreviations | a long list | a short one; add yours in `voxmacs-abbreviations` |
| macros | also macro copy and macro list; voice commands only | record, stop, play and save as; Emacs keyboard macros, so they mix keys and voice and C-x e plays them |
| not added | the formatters "list" and "word", "pad" and "percentages" pairs, "spike", "follow split", "inspect", "visualize"; Talon's "step line", since "step in" and "step over" already step by line; Talon's "funk cell <n>", "block comment <text>", "block comment line", "open block comment", Go's "if not err", Rust's traits, CSS's units and Markdown's "list one" | |
| code insertion | Talon's tables for about thirty languages | Python, Emacs Lisp, JavaScript, TypeScript, Go, Rust, C, C++, Java, Ruby, Lua, C#, CSS, HTML, Markdown, Kotlin, PHP, Scala, Elixir, R and SQL, with shorter lists of functions, methods, libraries and exceptions |
| a language's own commands | (Talon) said alone, as SQL's "select" and Markdown's "heading one" at the line start | keywords after "put" ("put select"); the phrases, as "heading one", type at the cursor |
| include, use | (Talon) C's "include", Rust's "use <library>" | "import" or "include" in every language |
| modifier chains | any length | up to three modifiers |
| outside the editor | apps, mouse, media keys | nothing outside Emacs |
| code cell | a notebook cell | the code from one "# %%" line to the next |
| hat shapes and colors | turned on and off in Cursorless's settings | `voxmacs-hat-colors` turns default colors off, `voxmacs-hat-shapes` and `voxmacs-hat-extra-colors` turn shapes, navy, apricot and user colors three and four on |
| no hats | hats are always drawn | `voxmacs-hats` off draws none, and the hat words stop being commands |
| your own commands | (Talon) `.talon` files, said anywhere in a chain | `phony-defun` rules of words, dictionaries, alternatives, optional words and final free words; said alone or anywhere in a chain |

## Actions and commands

<!-- Generated from the definitions by tools/docs.sh. -->
| | Cursorless / Talon | voxmacs |
|---|---|---|
| indent, dedent | the editor's indent size | `standard-indent` columns (four unless your mode sets it) |
| drag up, drag down | (Talon) move the line at the cursor | also take a target: "drag up air past bomb" |
| funk wrap | (Talon) wraps the selection | wraps a target |
| anno wrap | (Talon) wraps the selection | wraps a target |
| snip | inserts the editor's snippet | a snippet of `voxmacs-snippet-functions', yasnippet's by default |
| increment, decrement | a number target | every whole number in the target |
| phones | the next homophone of a word, from a long list, or a picker | every word of the target that has one changes, from a short list in `voxmacs-homophones' |
| arrange, shuffle, reverse | reorder several targets | also reorder the lines of a single target: "arrange air past bomb" |
| collapse, unfold | the editor's code folding | hide the target's lines after its first, wherever it is; "unfold" shows the folds on the target's lines |
| highlight |  | stays until the next "highlight"; highlighting the same targets again clears it |
| scout, scout all | the editor's find in file and find in files | isearch from the cursor; the project with `project-find-regexp` |
| follow | opens the link | also buttons, Org links and file names, and otherwise goes to the definition |
| hover | a popup | eldoc's documentation buffer |
| type deaf, relabel, quick fix, extract | the editor's language server | need eglot |
| break point | toggles a breakpoint | sets one, with gud or edebug; "clear break point" removes it |
| git stage, git no stage, git restore | the editor's source control | git itself, on the hunks the target's lines touch, in a saved file; remap the commands for diff-hl or magit |
| git accept | accepts the conflict's change | keeps the side of the conflict the target is in, with smerge |
| force python | sets the language everywhere | sets it for the current buffer, and only for languages Emacs has a mode for |
| scratch that | undoes the last thing you dictated | undoes the last voice command in every buffer it changed, and won't do anything if you've typed in one of them since |
| redo that | (Talon) redoes the last undo | redoes the last "scratch that" in every buffer it changed, until you say another command |
| math | (Talon) op plus, heard where the language has the operator | heard everywhere, refusing where the language has none of that name; Emacs Lisp gets a form, (+ ) |
| put | (Talon) one or more keywords | one keyword |
| phrase | (Talon) each language's own commands, as "self taught" and "state if let some" | words of every language's table, said alone: "self dot", "if let some" |
| anno | (Talon) Rust's macros | also Python's decorators and Java's annotations |
| raise | (Talon) Python's | every language with exceptions |
| except | (Talon) Python's | every language with exceptions |
| funky | (Talon) takes modifiers, as "pub funky" | no modifiers |
| before that | (Talon) moves before the last phrase, in any mode | in dictation mode; "front that" while awake |
| recent list | in a window | in the echo area, the last ten |
| copy to vocab | teaches the recognizer the word | types the word when you say it, as a replacement, since the dictation model can't learn words |
| split grow, split shrink, split widen, split narrow | (Talon) | five lines or columns, or as many as you say |
| command history | (Talon) a list on screen | the *voxmacs heard* buffer, with how each command went |
| help voxmacs | help cursorless, a cheat sheet in the browser | a help buffer of every action and command; "help alphabet", "help symbols", "help formatters", "help scopes", "help keys", "help pairs", "help operators", "help reserved" and "help snip" list those words, code words as typed in the language at point; M-x voxmacs-help-functions lists the common functions, methods and libraries |
| debug start | (Talon) the editor's debugger | edebug on the function at point in Emacs Lisp, gdb elsewhere; remap voxmacs-debug-start for dape |
| scroll up, scroll down | (Talon) scroll by the mouse wheel | half a window, or as many lines as you say; "page up" and "page down" are keys |
| tutorial <number>, tutorial list | starts one of several tutorials, or lists them | goes to a step of the one tutorial, or lists the steps |
| describe function, describe variable, describe symbol, customize face, manual | (Talon) types the name at the prompt | show it at once when the name is exact |
| find, find back, find next, find last | (Talon) hunt this, hunt next | wrap around, as isearch does |
| replace | (Talon) replace this | query-replace from the dictated text, asking for the replacement |
<!-- End of generated rows. -->

## Only in voxmacs

| Say | Does |
|---|---|
| run save buffer | `M-x save-buffer` |
| merge keep upper | `smerge-keep-upper` while `smerge-mode` is on; "outline" and "xref" say the commands of `outline-minor-mode` and xref buffers the same way |
| C-x z | says the last voice command again; `M-x voxmacs-say-chuck` chucks the selection |
| C-u, then a command | gives the Emacs command a custom action or command calls its prefix argument |
| prefix three | C-u 3 for the next command, typed or spoken; "prefix" alone is C-u |
| again | repeats the last command, typed or spoken |
| go ahead | RET in a prompt |
| cancel | C-g |
| take left paint | the target and the text before it, up to a space |
| take right paint | the target and the text after it, up to a space |
| take trim line | the target without the spaces around it |
| spell air bomb | types "ab", "ship air bomb" types "AB" |
| take long row one two five | line 125; "row" is the visible line ending in 25 |
| take inside car dollar | the inside of the $...$ around the cursor; "outside" with the dollars |
| bring car dot after air | brings a character; "number five" brings a number |
| bring clip after air | pastes the last kill; "bring air to clip" copies, "primary" is the X selection |
| bring air to register cap | copies to Emacs register c; "bring register cap after air" inserts it. Registers hold text only here, not positions |
| take seek get user | the next match after the cursor, wrapping around; "seek back" the one before. Words match in any case and across `_`, `-` and changes of case. The words run to the end of the phrase, so it is the last target |
| take this past mark | the Emacs mark; "yank" is the nearest copy of the last yanked text, "match" of the last search, "problem" the Flymake diagnostic on the cursor's line |
| narrow air, tidy air, fuse air | cursorfree's: narrows to the target ("widen buffer" undoes it), indents code or fills prose, removes its whitespace |
| switch buffer notes, occur todo | types the dictated words at the command's prompt and, when they name a buffer exactly, goes there |
| step in, step over, step out, continue, debug stop | Talon's debugger commands, while gud or edebug runs |
| bring this split two | brings the selection in window two; "split two" alone is the same, and "visible split two" or "line split two" work like other marks. Windows are numbered by winum when it's on, otherwise from the top left |

"run" takes a command's name with its hyphens as spaces. The names come
from every interactive command Emacs has loaded, so nothing is listed by
hand. Names with digits or punctuation can't be said. For parts that are
said differently from how they're spelled, set
`voxmacs-command-spellings`; by default "goto" is said "go to", so
`goto-line` is "run go to line".

Words are renamed with `voxmacs-spoken-forms`, not Cursorless's spoken
form files. It renames entries of the word lists (letters, actions,
commands, scopes...), not joining words such as "at". Renaming "split"
renames it in "split right" and the other split commands too. Custom actions
are `voxmacs-custom-actions`, not actions_custom.csv, and custom
commands `voxmacs-custom-commands`, not .talon files; both call Emacs
commands. Commands that run Lisp are `phony-defun`s, not .talon files:
one on targets takes `voxmacs-target` for `<user.cursorless_target>`
and `voxmacs-destination` for `<user.cursorless_destination>`, and
calls `voxmacs-command`, `voxmacs-get-text`, `voxmacs-insert` and the
others for Cursorless's actions of those names. `voxmacs-define-commands` takes `:when` with a mode, for
commands heard only while it is on, `voxmacs-define-actions` does the
same for actions, and `voxmacs-define-family` makes a mode's keymap, or
a list of its commands, into commands, as "merge" does for smerge. A
`[remap ...]` binding points "git stage", "step in" and the other
version control and debugger words at another package's commands.
Regex scopes are `voxmacs-custom-scopes`, not regex_scope_types.csv,
and match within a line. A scope from `voxmacs-define-scope` or a mark
from `voxmacs-define-mark` is said by its name.
[example-config.el](example-config.el) shows them beside the hat
settings.

Code scopes come from one table of tree-sitter node types for every
language, and from the language's own `treesit-thing-settings` (defun,
comment, string), not from per-language query files. A language's nodes
for a scope are added with `voxmacs-scopes-node-types`.
