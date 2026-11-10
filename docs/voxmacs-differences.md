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
| statement | state | |
| dash | kebab | kebab kept getting heard as "say" |
| sleep now | go to sleep | |

## Behavior

| | Cursorless / Talon | voxmacs |
|---|---|---|
| scratch that | undoes the last thing you dictated | undoes the last voice command, and won't do anything if you've typed in the buffer since |
| dictation | has a dictation mode | no dictation mode, say a formatter first ("say hello world") |
| hats | any visible editor | only the selected window, for now |
| code scopes like "funk" | any language with a parser | only in `prog-mode` buffers, for now |
| outside the editor | apps, mouse, media keys | nothing outside Emacs |

## Only in voxmacs

| Say | Does |
|---|---|
| run save buffer | `M-x save-buffer` |
| go ahead | RET in a prompt |
| cancel | C-g |

"run" takes a command's name with its hyphens as spaces. The names come
from every interactive command Emacs has loaded, so nothing is listed by
hand. Names with digits or punctuation can't be said. For parts that are
said differently from how they're spelled, set
`voxmacs-command-spellings`, for example `(("goto" . "go to"))`.
