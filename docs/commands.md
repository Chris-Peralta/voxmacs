# Actions and commands

Generated from the definitions by tools/docs.sh. Each is also an
Emacs command, `voxmacs-say-` and its words with hyphens: M-x runs
an action on the selection or the cursor.

## Actions

Say the action, then a target: "chuck air".

| Say | Does |
|---|---|
| take | Select the targets, or put a cursor at each position. |
| front | Put a cursor before each target. |
| post | Put a cursor after each target. |
| change | Delete the targets, leaving a cursor in each place. |
| drink | Open a line above each target. |
| pour | Open a line below each target. |
| extend | Select the targets too (Cursorless "append"). |
| extend front | Add a cursor before each target. |
| extend post | Add a cursor after each target. |
| place | Limit the next "every instance" to the targets, or start "next instance" after them (Cursorless "from"). |
| chuck | Delete the targets and the space around them. |
| bring | Copy the targets to the cursor, or position the destinations. |
| move | Bring the targets, then delete them. |
| swap | Exchange the targets with the destination. |
| clone | Copy each target after itself. |
| clone up | Copy each target before itself. |
| copy | Copy the targets to the kill ring. |
| carve | Kill the targets. |
| paste | Bring the last kill to or beside the target. |
| give | Drop the selection and the cursors on the targets (Cursorless "give"). |
| comment | Comment or uncomment the targets' lines. |
| indent | Shift the targets' lines right by `standard-indent`. |
| dedent | Shift the targets' lines left by `standard-indent`. |
| join | Join each target's lines, or its line with the next. |
| break | Start a new line at each target. |
| drop | Insert a blank line above each target. |
| float | Insert a blank line below each target. |
| puff | Insert a blank line above and below each target. |
| drag up | Move the targets' lines up one line (Talon). |
| drag down | Move the targets' lines down one line (Talon). |
| wrap | Put the delimiters name, or spaces for "void", around the targets. |
| repack | Replace the delimiters around the targets with name's. |
| call | Wrap the destinations, or the selection, as a call to the targets. |
| format | Rewrite the targets as formatter says. |
| increment | Add one to each number in the targets. |
| decrement | Take one from each number in the targets. |
| arrange | Sort the targets, or one target's lines (Cursorless "sort"). |
| shuffle | Shuffle the targets, or one target's lines. |
| reverse | Reverse the targets, or one target's lines. |
| crown | Scroll the target to the top of its window. |
| center | Scroll the target to the middle of its window. |
| bottom | Scroll the target to the bottom of its window. |
| collapse | Hide the targets' lines after their first, with an ellipsis. |
| unfold | Show the folds on the targets' lines. |
| flash | Highlight the targets for a second. |
| highlight | Highlight the targets until the next "highlight"; highlighting the same targets again clears them. |
| scout | Search the buffer for the target's text from the cursor, with isearch. |
| scout all | Search the project for the target's text. |
| follow | Call `voxmacs-follow` at the targets. |
| define | Call `xref-find-definitions` at the targets. |
| reference | Call `xref-find-references` at the targets. |
| hover | Call `voxmacs-hover` at the targets. |
| type deaf | Call `eglot-find-typeDefinition` at the targets. |
| relabel | Call `eglot-rename` at the targets. |
| quick fix | Call `eglot-code-action-quickfix` at the targets. |
| extract | Call `eglot-code-action-extract` at the targets. |

## Commands

| Say | Does |
|---|---|
| wake | Start listening for commands. |
| sleep now | Stop listening for anything but the wake phrase. |
| cancel cancel | Throw the utterance away. |
| command mode | Take awake speech as commands only. |
| dictation mode | Type everything said, but dictation mode's commands. |
| mixed mode | Run commands, and type anything else said. |
| force | Edit the selected buffer as language, as inside a code block. |
| clear language mode | Go back to the selected buffer's own language. |
| scratch that | Undo the last voice command, in every buffer it changed. |
| redo that | Redo what "scratch that" undid. |
| repeat that | Run the last command once more, or count more times. |
| again | Run the last command once more. |
| twice | Run the last command once more, making two. |
| times | Run the last command until it has run count times. |
| macro record | Start recording a voice macro. |
| macro stop | Stop recording, keeping the macro. |
| macro play | Run the last macro, or the saved macro text. |
| macro save | Save the last macro under the name text. |
| type | Type the symbol's text, such as "=>" for "dub arrow". |
| number | Type the digits text. |
| spell | Type the letters spelled. |
| ship | Type the letters spelled, in capitals. |
| brief | Type the abbreviation spoken as name. |
| pair | Type the paired delimiters name names, with point between them. |
| key | Press keys, each a list of modifier words and a key word. |
| run | Run the Emacs command spoken as name, prompting as M-x does. |
| go ahead | Confirm the current prompt. |
| cancel | Cancel the current prompt. |
| prose | Type text as prose. |
| dictate | Type text as formatter formats it. |
| spell that | Type the letters spelled, formatted when formatter says how. |
| format selection | Reformat the selection as formatter says. |
| scratch selection | Delete the selection. |
| select that | Select what the last command acted on. |
| capital | Capitalize the next phrase. |
| no cap | Take the capital off the next phrase. |
| no space | Join the next phrase to the text before it. |
| capital that | Capitalize the last phrase. |
| no cap that | Take the capital off the last phrase. |
| no space that | Join the last phrase to the text before it. |
| go | Move point count units toward name, a direction. |
| go line start | Move point to the start of the line. |
| go line end | Move point to the end of the line. |
| select | Extend the selection count units toward name, a direction. |
| clear | Delete count units toward name, a direction, and the selection, as Talon extends the selection and then deletes. |
| recent list | Show the phrases dictated last, numbered. |
| recent repeat | Type a recent phrase again: count 1 is the newest. |
| recent copy | Copy a recent phrase to the kill ring: count 1 is the newest. |
| copy to vocabulary | Teach dictation the selected word, said as text or as it reads. |
| copy to replacements | Type the selection whenever text is dictated. |
| split right | Call `voxmacs-split-right`. |
| split down | Call `voxmacs-split-down`. |
| split next | Call `other-window`. |
| split last | Call `voxmacs-split-last`. |
| split solo | Call `delete-other-windows`. |
| split max | Call `maximize-window`. |
| split rebalance | Call `balance-windows`. |
| split grow | Call `voxmacs-split-grow`. |
| split shrink | Call `voxmacs-split-shrink`. |
| tab next | Call `tab-next`. |
| tab previous | Call `tab-previous`. |
| tab close | Call `tab-close`. |
| tab open | Call `tab-new`. |
| scroll up | Scroll the window back count lines, or half a window. |
| scroll down | Scroll the window forward count lines, or half a window. |
| go split | Select window number count. |
