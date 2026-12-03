# Actions and commands

Generated from the definitions by tools/docs.sh; `M-x voxmacs-help`
lists the same with your spoken forms and custom rows. Words in
`<angle brackets>` name a list or a rule, such as `<target>` for a hat
or "this" and `<small>` for a number; [brackets] are optional. The
last target can also be "seek" or "seek back" and its text: "take
seek total" selects the next "total" after the cursor. Each is also an
Emacs command, `voxmacs-say-` and its words with hyphens: M-x runs an
action on the selection or the cursor.

## Actions

| Say | Does |
|---|---|
| `take <target>` | Select the targets, or put a cursor at each position. |
| `front <target>` | Put a cursor before each target. |
| `post <target>` | Put a cursor after each target. |
| `change <target>` | Delete the targets, leaving a cursor in each place. |
| `drink <target>` | Start a new instance of each target's scope before it, or open a line above a target with no scope. |
| `pour <target>` | Start a new instance of each target's scope after it, or open a line below a target with no scope. |
| `extend <target>` | Select the targets too (Cursorless "append"). |
| `extend front <target>` | Add a cursor before each target. |
| `extend post <target>` | Add a cursor after each target. |
| `place <target>` | Limit the next "every instance" to the targets, or start "next instance" after them (Cursorless "from"). |
| `chuck <target>` | Delete the targets and the space around them. |
| `bring <target> [<position> <target>]` | Copy the targets to the cursor, or position the destinations. |
| `move <target> [<position> <target>]` | Bring the targets, then delete them. |
| `swap <span> with <span>` | Exchange the targets with the destination. |
| `clone <target>` | Copy each target after itself. |
| `clone up <target>` | Copy each target before itself. |
| `copy <target>` | Copy the targets to the kill ring. |
| `carve <target>` | Kill the targets. |
| `paste <position> <target>` | Bring the last kill to or beside the target. |
| `give <target>` | Drop the selection and the cursors on the targets (Cursorless "give"). |
| `comment <target>` | Comment or uncomment the targets' lines. |
| `indent <target>` | Shift the targets' lines right by `standard-indent`. |
| `dedent <target>` | Shift the targets' lines left by `standard-indent`. |
| `join <target>` | Join each target's lines, or its line with the next. |
| `break <target>` | Start a new line at each target. |
| `drop <target>` | Insert a blank line above each target. |
| `float <target>` | Insert a blank line below each target. |
| `puff <target>` | Insert a blank line above and below each target. |
| `drag up [<target>]` | Move the targets' lines up one line (Talon). |
| `drag down [<target>]` | Move the targets' lines down one line (Talon). |
| `<pair> wrap <target>`, `<void> wrap <target>`, `<snippet> wrap <target>` | Put the delimiters name, or spaces for "void", around the targets, or wrap them in the snippet SNIPPET. |
| `funk wrap <codefunction> <target>` | Wrap the targets in a call of the common function name in their language, as "print(x)". |
| `anno wrap <annotation> <target>` | Wrap the targets in the macro or annotation name of their language, as "vec![x]" in Rust. |
| `snip <snippet> [<position> <target>]` | Insert the snippet SNIPPET at the cursor, or in place of the targets after "to", or after or before them. |
| `snip make <target>` | Start a new snippet holding the targets' text. |
| `<pair> repack <target>`, `<void> repack <target>` | Replace the delimiters around the targets with name's. |
| `call <target> [on <target>]` | Wrap the destinations, or the selection, as a call to the targets. |
| `format <formatter> at <target>`, `format <reformatter> at <target>` | Rewrite the targets as formatter says. |
| `increment <target>` | Add one to each number in the targets. |
| `decrement <target>` | Take one from each number in the targets. |
| `phones <target>` | Replace each word of the targets that has a homophone with the next one. |
| `arrange <target>` | Sort the targets, or one target's lines (Cursorless "sort"). |
| `shuffle <target>` | Shuffle the targets, or one target's lines. |
| `reverse <target>` | Reverse the targets, or one target's lines. |
| `crown <target>` | Scroll the target to the top of its window. |
| `center <target>` | Scroll the target to the middle of its window. |
| `bottom <target>` | Scroll the target to the bottom of its window. |
| `collapse <target>` | Hide the targets' lines after their first, with an ellipsis. |
| `unfold <target>` | Show the folds on the targets' lines. |
| `flash <target>` | Highlight the targets for a second. |
| `highlight <target>` | Highlight the targets until the next "highlight"; highlighting the same targets again clears them. |
| `scout <target>` | Search the buffer for the target's text from the cursor, with isearch. |
| `scout all <target>` | Search the project for the target's text. |
| `follow <target>` | Call `voxmacs-follow` at the targets. |
| `define <target>` | Call `xref-find-definitions` at the targets. |
| `reference <target>` | Call `xref-find-references` at the targets. |
| `hover <target>` | Call `voxmacs-hover` at the targets. |
| `type deaf <target>` | Call `eglot-find-typeDefinition` at the targets. |
| `relabel <target>` | Call `eglot-rename` at the targets. |
| `quick fix <target>` | Call `eglot-code-action-quickfix` at the targets. |
| `extract <target>` | Call `eglot-code-action-extract` at the targets. |
| `narrow <target>` | Call `narrow-to-region` at the targets. |
| `tidy <target>` | Call `voxmacs-tidy-region` at the targets. |
| `fuse <target>` | Call `voxmacs-fuse-region` at the targets. |
| `break point <target>` | Call `voxmacs-break-point` at the targets. |
| `clear break point <target>` | Call `voxmacs-clear-break-point` at the targets. |
| `git stage` | Call `voxmacs-git-stage` at the targets. |
| `git no stage` | Call `voxmacs-git-unstage` at the targets. |
| `git restore` | Call `voxmacs-git-revert` at the targets. |
| `git accept` | Call `voxmacs-git-accept` at the targets. |

## Commands

| Say | Does |
|---|---|
| `wake` | Start listening for commands. |
| `sleep now` | Stop listening for anything but the wake phrase. |
| `cancel cancel` | Throw the utterance away. |
| `command mode` | Take awake speech as commands only. |
| `dictation mode` | Type everything said, but dictation mode's commands. |
| `mixed mode` | Run commands, and type anything else said. |
| `force <language>` | Edit the selected buffer as language, as inside a code block. |
| `clear language mode` | Go back to the selected buffer's own language. |
| `scratch that` | Undo the last voice command, in every buffer it changed. |
| `redo that` | Redo what "scratch that" undid. |
| `repeat that [<small> [times]]` | Run the last command once more, or count more times. |
| `again` | Run the last command once more. |
| `twice` | Run the last command once more, making two. |
| `<small> times`, `repeat that [<small> [times]]` | Run the last command until it has run count times. |
| `macro record` | Start recording a keyboard macro, as C-x (. |
| `macro stop` | Stop recording the keyboard macro, as C-x ). |
| `macro play [<macro>]` | Run the last keyboard macro, or the saved macro text. |
| `macro save as <text>` | Save the last keyboard macro under the name text. |
| `<typed>` | Type the symbol's text, such as "=>" for "dub arrow". |
| `number <number>` | Type the digits text. |
| `spell <letters>` | Type the letters spelled. |
| `ship <letters>` | Type the letters spelled, in capitals. |
| `brief <abbreviation>` | Type the abbreviation spoken as name. |
| `date insert` | Type today's date, as 2026-01-31. |
| `timestamp insert` | Type the date and time, as 2026-01-31 13:45:00. |
| `padding` | Type two spaces, with point between them. |
| `pad <symbol>` | Type a symbol with a space on each side, as " + " for "pad plus". |
| `<pair>` | Type the paired delimiters name names, with point between them. |
| `math <operator>` | Type an operator in the language at point, such as " + " for "math plus" in Python. |
| `is <comparison>` | Type a comparison in the language at point, such as " == " for "is equal" in Python. |
| `put <keyword>` | Type a keyword in the language at point. |
| `type <codetype>` | Type a type in the language at point. |
| `returns <codetype>` | Type a function's return type in the language at point, such as " -> int" in Python. |
| `is type <codetype>` | Type a type after a name in the language at point, such as ": int" in Python. |
| `cast to <codetype>` | Type a conversion to a type in the language at point, such as "(int)" in C. |
| `<phrase>` | Type what the words said alone type in the language at point, such as "self." for "self dot" in Python. |
| `funk <codefunction>` | Type a call of a common function in the language at point, with point in its arguments. |
| `dot <codemethod>` | Type a call of a common method in the language at point, such as ".append()" in Python, with point in its arguments. |
| `import <library>` | Type an import of a common library in the language at point. |
| `include <library>` | Type an import of a common library in the language at point, as "import" does. |
| `anno <annotation>` | Type a decorator, annotation or macro in the language at point, such as "@property" in Python. |
| `raise <exception>` | Type the raising of an exception in the language at point, with point in its arguments. |
| `except <exception>` | Type the catching of an exception in the language at point. |
| `funky <text>` | Start a function in the language at point, named by the dictated text in the language's naming convention, with point in its parameters. |
| `<letter>`, `<symbol>`, `<arrow>`, `<specialkey>`, `<fkey>`, `<press> <keys>`, `<press> <mods>` | Press keys, each a list of modifier words and a key word. |
| `run <emacs>` | Run the Emacs command spoken as name, prompting as M-x does. |
| `go ahead` | Confirm the current prompt. |
| `cancel` | Cancel the current prompt. |
| `prose` | Type text as prose. |
| `<formatter> paste`, `<formatter> <text>`, `formatted <formatter> <text>` | Type text as formatter formats it, or without text the last kill ("snake paste"), its words unformatted unless formatter is for prose. |
| `spell that [<formatter>] <letters>` | Type the letters spelled, formatted when formatter says how. |
| `format selection <formatter>` | Reformat the selection as formatter says. |
| `scratch selection` | Delete the selection. |
| `select that` | Select what the last command acted on. |
| `before that` | Put the cursor before what the last command acted on. |
| `capital` | Capitalize the next phrase. |
| `no cap` | Take the capital off the next phrase. |
| `no space` | Join the next phrase to the text before it. |
| `capital that` | Capitalize the last phrase. |
| `no cap that` | Take the capital off the last phrase. |
| `no space that` | Join the last phrase to the text before it. |
| `go <vertical> <small> <lineunit>`, `go <horizontal> <small> <textunit>` | Move point count units toward name, a direction. |
| `go line start` | Move point to the start of the line. |
| `go line end` | Move point to the end of the line. |
| `select <horizontal> <small> <textunit>` | Extend the selection count units toward name, a direction. |
| `clear <horizontal> <small> <textunit>` | Delete count units toward name, a direction, and the selection, as Talon extends the selection and then deletes. |
| `recent list` | Show the phrases dictated last, numbered. |
| `recent repeat <small>` | Type a recent phrase again: count 1 is the newest. |
| `recent copy <small>` | Copy a recent phrase to the kill ring: count 1 is the newest. |
| `copy to vocabulary`, `copy to vocabulary as <text>` | Teach dictation the selected word, said as text or as it reads. |
| `copy to replacements as <text>` | Type the selection whenever text is dictated. |
| `split right` | Call `voxmacs-split-right`. |
| `split down` | Call `voxmacs-split-down`. |
| `split next` | Call `other-window`. |
| `split last` | Call `voxmacs-split-last`. |
| `split solo` | Call `delete-other-windows`. |
| `split max` | Call `maximize-window`. |
| `split rebalance` | Call `balance-windows`. |
| `split clear` | Call `delete-window`. |
| `split flip` | Call `window-swap-states`. |
| `split grow [<small>]` | Call `voxmacs-split-grow`. |
| `split shrink [<small>]` | Call `voxmacs-split-shrink`. |
| `split widen [<small>]` | Call `voxmacs-split-widen`. |
| `split narrow [<small>]` | Call `voxmacs-split-narrow`. |
| `tab next` | Call `tab-next`. |
| `tab previous` | Call `tab-previous`. |
| `tab close` | Call `tab-close`. |
| `tab open` | Call `tab-new`. |
| `tab restore` | Call `tab-undo`. |
| `tab duplicate` | Call `tab-duplicate`. |
| `go tab final` | Call `voxmacs-tab-final`. |
| `mark` | Call `set-mark-command`. |
| `go back` | Call `pop-to-mark-command`. |
| `global go back` | Call `pop-global-mark`. |
| `rectangle kill` | Call `kill-rectangle`. |
| `rectangle copy` | Call `copy-rectangle-as-kill`. |
| `rectangle yank` | Call `yank-rectangle`. |
| `rectangle open` | Call `open-rectangle`. |
| `rectangle clear` | Call `clear-rectangle`. |
| `rectangle type` | Call `string-rectangle`. |
| `rectangle mark` | Call `rectangle-mark-mode`. |
| `rectangle number` | Call `rectangle-number-lines`. |
| `term left [<small>]` | Call `backward-sexp`. |
| `term right [<small>]` | Call `forward-sexp`. |
| `term up [<small>]` | Call `backward-up-list`. |
| `term down [<small>]` | Call `down-list`. |
| `term kill [<small>]` | Call `kill-sexp`. |
| `transpose char [<small>]` | Call `transpose-chars`. |
| `transpose word [<small>]` | Call `transpose-words`. |
| `transpose line [<small>]` | Call `transpose-lines`. |
| `transpose term [<small>]` | Call `transpose-sexps`. |
| `transpose sentence [<small>]` | Call `transpose-sentences`. |
| `find next` | Call `voxmacs-search-next`. |
| `find last` | Call `voxmacs-search-last`. |
| `widen buffer` | Call `widen`. |
| `tutorial resume` | Call `voxmacs-tutorial-resume`. |
| `tutorial list` | Call `voxmacs-tutorial-list`. |
| `command history` | Call `voxmacs-heard`. |
| `help voxmacs` | Call `voxmacs-help`. |
| `help alphabet` | Call `voxmacs-help-alphabet`. |
| `help symbols` | Call `voxmacs-help-symbols`. |
| `help formatters` | Call `voxmacs-help-formatters`. |
| `help scopes` | Call `voxmacs-help-scopes`. |
| `help keys` | Call `voxmacs-help-keys`. |
| `help pairs` | Call `voxmacs-help-pairs`. |
| `help operators` | Call `voxmacs-help-operators`. |
| `help reserved` | Call `voxmacs-help-keywords`. |
| `help snip` | Call `voxmacs-help-snippets`. |
| `debug start` | Call `voxmacs-debug-start`. |
| `scroll up [<small>]` | Scroll the window back count lines, or half a window. |
| `scroll down [<small>]` | Scroll the window forward count lines, or half a window. |
| `prefix [<small>]` | Give the next command count as its prefix argument, or C-u without one. |
| `go split <small>` | Select window number count. |
| `tutorial <small>` | Go to the tutorial's step count, opening the tutorial. |
| `go tab <small>` | Select tab number count. |
| `describe function <text>` | Call `describe-function`. |
| `describe variable <text>` | Call `describe-variable`. |
| `describe symbol <text>` | Call `describe-symbol`. |
| `customize face <text>` | Call `customize-face`. |
| `apropos <text>` | Call `apropos`. |
| `manual <text>` | Call `info-display-manual`. |
| `find <text>` | Call `voxmacs-search-forward`. |
| `find back <text>` | Call `voxmacs-search-backward`. |
| `replace <text>` | Call `query-replace`. |
| `switch buffer <text>` | Call `switch-to-buffer`. |
| `occur <text>` | Call `occur`. |
| `help search <text>` | Call `voxmacs-help-search`. |
