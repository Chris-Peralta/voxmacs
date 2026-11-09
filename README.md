# voxmacs

Voice-driven editing for Emacs, in the spirit of Cursorless, without Talon.
Hats come from [hatty.el](https://github.com/ErikPrantare/hatty.el);
actions from [cursorfree.el](https://github.com/ErikPrantare/cursorfree.el).
`M-x voxmacs-tutorial` to get started.

Status: prototype, Linux only.

## How it works

1. `voiced`, a Go helper, listens to the microphone and recognizes whole
   commands with Sherpa-ONNX, restricted to the grammar Emacs sends it.
2. It reports them to Emacs as JSON lines over stdin/stdout
   (`helper/internal/protocol`).
3. Emacs parses the phrase, resolves the hat, and edits the buffer as one
   undo step.

The grammar lives in `grammar/vocabulary.json`, read by both the Elisp
parser and the Go helper. `grammar/conformance.json` keeps them in step.

## Commands

`M-x voxmacs-tutorial` walks through everything below, with
practice text.

- `voxmacs-on`: start listening (awake). `voxmacs-off`: stop the helper
  and close the microphone.
- `voxmacs-sleep` / `voxmacs-wake`, or say "sleep now" and the wake phrase.
- `voxmacs-run-command`: type a command instead of speaking it.
- `voxmacs-record-session`: record audio and events of a session, to turn a
  failure into a test clip.

Spoken: `<action> [<color>] <letter>`, with actions take, chuck, bring,
pre and post (cursor before or after the target) and change (delete it,
leaving the cursor there); "scratch that" undoes the last voice command.
In place of a hat, "this" is the selection or the word at the cursor, and
"that" is what the last voice command acted on: "change this", "post that".
In programming buffers (`voxmacs-vocabulary` set to `code`), an optional
scope comes after the action: line, block, funk (function), arg or
statement, as in "chuck funk blue apple". A scope alone means the one
around the cursor: "take funk".

"run" and a command's name, with its hyphens as spaces, opens `M-x`
with that command filled in: "run save buffer" gives `M-x save-buffer`.
Say "go ahead" to press RET in a prompt, or "cancel" for C-g. The names come
from every interactive command Emacs has loaded, so nothing is listed by
hand. Names with digits or punctuation can't be said. For parts that are
said differently from how they're spelled, set
`voxmacs-command-spellings`, for example `(("goto" . "go to"))`.

## Layout

- `lisp/`: the Emacs package. `lisp/test/`: ERT tests and a fake helper.
- `helper/`: the Go module: `cmd/voiced` (the helper), `cmd/bakeoff`
  (recognizer measurements), `cmd/testaudio` (test-set generator).
- `grammar/`: the shared vocabulary and conformance cases.
- `tools/`: `check.sh` (the verification loop; `make check` runs it),
  `fetch-testdata/` (pinned downloads), `bakeoff/` (configs),
  `e2e/` (end-to-end suite), `build-dist.sh`, `deps.sh`.
- `testdata/`: the command script, session specs and the CI subset.
  Large downloads go to `testdata/external/` (gitignored).

## Building and testing

```sh
tools/fetch-testdata/fetch.sh    # models and datasets, several GB
tools/build-dist.sh              # dist/voiced plus its shared libraries
tools/check.sh                   # go vet/test, ERT, regression, end to end
```

`make` is optional; `make check` only calls `tools/check.sh`.

## Dependencies

- Emacs 29+, for built-in tree-sitter.
- hatty.el: allocates and draws the hats.
- cursorfree.el (cursorfree-core only): the take, chuck and bring actions.
- Sherpa-ONNX Go bindings (`github.com/k2-fsa/sherpa-onnx-go`, Apache-2.0):
  the recognizer, keyword spotter, VAD and the TTS used to make test audio.
- malgo (`github.com/gen2brain/malgo`): microphone capture through
  miniaudio, with nothing to install at build time.
- Silero VAD model: endpointing for the open-vocabulary and CTC modes,
  whose own trailing-blank endpoints cut commands short.
- ffmpeg (test tools only): decodes LibriSpeech FLAC.
- Python 3 (tests only): runs the fake helper for the bridge tests.
