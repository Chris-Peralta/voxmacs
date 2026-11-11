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

## Behavior

| | Cursorless / Talon | voxmacs |
|---|---|---|
| scratch that | undoes the last thing you dictated | undoes the last voice command in every buffer it changed, and won't do anything if you've typed in one of them since |
| dictation | has a dictation mode | no dictation mode, say a formatter first ("say hello world") |
| code scopes like "funk" | any language with a parser | need a tree-sitter parser, except funk, arg, statement, string, comment, call, list, map and identifier |
| ordinals | any, with counts ("first three lines") | first to fifth, no counts yet |
| modifier chains | any length | up to three modifiers |
| outside the editor | apps, mouse, media keys | nothing outside Emacs |
| code cell | a notebook cell | the code from one "# %%" line to the next |
| force python | sets the language everywhere | sets it for the current buffer, and only for languages Emacs has a mode for |

## Only in voxmacs

| Say | Does |
|---|---|
| run save buffer | `M-x save-buffer` |
| go ahead | RET in a prompt |
| cancel | C-g |
| take left paint | the target and the text before it, up to a space |
| take right paint | the target and the text after it, up to a space |
| take trim line | the target without the spaces around it |

"run" takes a command's name with its hyphens as spaces. The names come
from every interactive command Emacs has loaded, so nothing is listed by
hand. Names with digits or punctuation can't be said. For parts that are
said differently from how they're spelled, set
`voxmacs-command-spellings`, for example `(("goto" . "go to"))`.
