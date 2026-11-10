# voxmacs

Emacs native voice editing and dictation based on [Cursorless](https://www.cursorless.org/) and
[Talon](https://talonvoice.com/) with the engines running in Go.

Hats come from [hatty.el](https://github.com/ErikPrantare/hatty.el);
actions from [cursorfree.el](https://github.com/ErikPrantare/cursorfree.el);
several cursors from [multiple-cursors.el](https://github.com/magnars/multiple-cursors.el).
`M-x voxmacs-tutorial` to get started.

Status: prototype, Linux only.

## Who should use this?

People who can't use Cursorless or Talon. People who want something mostly
Emacs native.

## How it works

1. `voiced`, a Go helper, listens to the microphone and recognizes whole
   commands with [Sherpa-ONNX](https://github.com/k2-fsa/sherpa-onnx), restricted to the grammar Emacs sends it.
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

### Differences from Cursorless and Talon

Say "run" and a command's name, with its hyphens as spaces, opens `M-x`
with that command filled in: "run save buffer" gives `M-x save-buffer`.
Say "go ahead" to press RET in a prompt, or "cancel" for C-g. The names come
from every interactive command Emacs has loaded, so nothing is listed by
hand. Names with digits or punctuation can't be said. For parts that are
said differently from how they're spelled, set
`voxmacs-command-spellings`, for example `(("goto" . "go to"))`.

The alphabet. Due to the above feature and using different
models, the alphabet has been changed but you can try using the standard
[Talon alphabet](https://github.com/talonhub/community). The alphabet and any new commands have been chosen to
limit mishearings and performance.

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

- [Emacs](https://www.gnu.org/software/emacs/) 29+, for built-in tree-sitter.
- [hatty.el](https://github.com/ErikPrantare/hatty.el): allocates and draws the hats.
- [cursorfree.el](https://github.com/ErikPrantare/cursorfree.el) (cursorfree-core only): the editing actions, such as take, chuck, bring, move and swap.
- [multiple-cursors.el](https://github.com/magnars/multiple-cursors.el): a cursor per target for lists and "every", as in "take air and bomb".
- [Sherpa-ONNX Go bindings](https://github.com/k2-fsa/sherpa-onnx-go) (Apache-2.0):
  the recognizer, keyword spotter, VAD and the TTS used to make test audio.
- [malgo](https://github.com/gen2brain/malgo): microphone capture through
  [miniaudio](https://miniaud.io/), with nothing to install at build time.
- [Parakeet TDT 0.6B v2](https://huggingface.co/nvidia/parakeet-tdt-0.6b-v2)
  (NVIDIA, CC BY 4.0; int8 export by sherpa-onnx),
  optional: transcribes dictation. About 480 MB to download and 1 GB of
  memory. `voiced -dictation-model none` turns it off.
- [Silero VAD](https://github.com/snakers4/silero-vad) model: endpointing for the open-vocabulary and CTC modes,
  whose own trailing-blank endpoints cut commands short.
- [ffmpeg](https://ffmpeg.org/) (test tools only): decodes LibriSpeech FLAC.
- Python 3 (tests only): runs the fake helper for the bridge tests.

Test data, downloaded by `tools/fetch-testdata/fetch.sh` and never
committed in full: [LibriSpeech](https://www.openslr.org/12) (speech and
spliced commands), [RIRs and noises](https://www.openslr.org/28)
(reverb), [ESC-50](https://github.com/karolpiczak/ESC-50) (noise, CC
BY-NC, test use only),
[Speech Commands](https://www.tensorflow.org/datasets/catalog/speech_commands)
(negatives), and the
[Sherpa-ONNX TTS models](https://k2-fsa.github.io/sherpa/onnx/tts/) that
synthesize command audio.
