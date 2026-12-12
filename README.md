# voxmacs

Emacs native voice editing and dictation based on [Cursorless](https://www.cursorless.org/) and
[Talon](https://talonvoice.com/) with the engines running in Go.

Hats come from [hatty.el](https://github.com/ErikPrantare/hatty.el);
actions from [cursorfree.el](https://github.com/ErikPrantare/cursorfree.el);
several cursors from [multiple-cursors.el](https://github.com/magnars/multiple-cursors.el);
the grammar is [phony.el](https://github.com/ErikPrantare/phony.el) rules.
`M-x voxmacs-tutorial` to get started.

Status: prototype. Runs on Linux and macOS (macOS not yet tried on a real Mac), not Windows.

## Who should use this?

People who can't use Cursorless or Talon. People who want something mostly
Emacs native.

## How it works

1. `incant`, the speech engine, in Go, listens to the microphone and
   recognizes whole commands with
   [Sherpa-ONNX](https://github.com/k2-fsa/sherpa-onnx), restricted to the
   grammar Emacs sends it. It runs as a daemon (on macOS, Incant.app), started the
   first time Emacs connects and kept running across Emacs restarts, so
   its models and grammars stay loaded. It holds the microphone only
   while Emacs is connected.
2. It parses each phrase into commands: the template each matched, its
   words and values, and what the grammar's meanings make of them. It
   sends them to Emacs with JSON-RPC, framed as LSP's, which Emacs speaks
   with its own `jsonrpc.el` (`incant/schema/protocol.md`), through
   `incant connect`. Emacs tells it when a phrase's commands have run or
   been refused.
3. Emacs reads each command's targets, resolves the hats, and edits the
   buffer as one undo step. Each phrase runs as an Emacs command,
   `voxmacs-voice-command`, so command hooks run and keyboard macros
   record it. While another command waits for input, as
   `query-replace` does, a key sequence is half typed or a transient
   menu is open, the phrase runs right away instead.

The grammar is phony.el rules in `tome/voxmacs-vocabulary.el`. Emacs
builds from them the grammar it sends Incant, which is the only parser.
Words typed rather than said, as `M-x voxmacs-run-command` takes them,
go to a second `incant stdio -parse-only`, which loads no model. A
user's own phony command is the exception: Incant names
the rule and its words, and phony parses those words against that rule
alone. `tome/tools/phony-export.sh` writes the same grammar to
`tome/grammar/vocabulary.json`, which the measurement tools read;
`tome/grammar/conformance.json` holds the commands its phrases mean.

## Commands

`M-x voxmacs-tutorial` walks through everything below, with
practice text.

- `voxmacs-on`: start listening (awake). `voxmacs-off`: disconnect from
  Incant, which closes the microphone. The daemon exits after 30 minutes
  with no client, and when you log out.
- `voxmacs-sleep` / `voxmacs-wake`, or say "sleep now" and the wake phrase.
  Incant hears both itself, so they work whatever Emacs is doing.
- `voxmacs-mute` closes the microphone, so not even the wake phrase is
  heard, and `voxmacs-unmute` opens it again (`voxmacs-toggle-mute` does
  either).
- Push to talk: bind `voxmacs-hold` and `voxmacs-release` to keys. Once
  you hold, Incant hears only while held, and releasing ends what
  you said at once. `voxmacs-listen-always` goes back to always hearing.
- `voxmacs-select-microphone` picks the microphone. Incant keeps the
  choice for later starts.
- With `voxmacs-explain-rejections` on, *voxmacs-log* names, for speech
  that was no command, the command it came closest to and the first
  word that did not fit.
- Say several commands at once: "chuck air take bomb". Put "then" before
  and after a command that can be one word, such as a key or a letter
  ("chuck air then bomb"). Dictated text runs to the end of the
  utterance unless "over" ends it before a command that can't be one
  word ("snake user name over take air"). Each runs as its own command, so "scratch
  that" undoes the last; if one is refused the rest are dropped, and
  "cancel cancel" at the end drops them all.
- Say "dictation mode" to type everything you say, "mixed mode" to run
  commands and type everything else, and "command mode" to go back. Both
  need the dictation model. With `voxmacs-mixed-code-names`, mixed mode
  types what isn't a command in code as a name in the language's style
  (get_user_name in Python, getUserName in JavaScript).
- Hats come in more shapes and two more colors ("chuck blue fox air") once
  you set `voxmacs-hat-shapes` and `voxmacs-hat-extra-colors`, and in
  fewer colors with `voxmacs-hat-colors`. Turn them off with `voxmacs-hats`
  and name targets by scope, row and marks instead.
- Name a target by its text: "take seek total" selects the next "total"
  after the cursor, "chuck seek back total" deletes the one before.
- Rename words, letters and commands with `voxmacs-spoken-forms`. Call
  any Emacs command at a target with `voxmacs-custom-actions`, or with
  no target with `voxmacs-custom-commands`. Teach a code scope a
  language's tree-sitter nodes with `voxmacs-scopes-node-types`, or add
  a scope that a regexp matches with `voxmacs-custom-scopes`.
  [tome/docs/example-config.el](tome/docs/example-config.el) shows them and the
  hat settings.
- Add your own commands with `phony-defun`:

  ```elisp
  (phony-define-dictionary my-greeting
    '(("morning" . "Good morning") ("evening" . "Good evening")))
  (phony-defun my-salute ("salute" my-greeting) :interactive t
    (insert my-greeting))
  ```

  "salute morning" then types "Good morning", alone or in a chain like
  any other command ("chuck air then salute morning then salute
  evening"). Rules may use anything phony's Talon export can: words,
  dictionaries, other rules, open rules and interfaces, `(| ...)`, `(?
  ...)`, `(+ ...)` and `(* ...)`, one free word (`phony--builtin-word`)
  and free words (`phony--builtin-phrase`) anywhere. A rule that refers
  to itself is left out with a warning, as phony refuses it too. voxmacs
  hasn't measured your words, so the recognizer may confuse them with
  its own, and free words before more words keep the recognizer's
  spelling rather than the dictation model's. While `voxmacs-mode` is
  on, voxmacs is phony's recognition engine.

  A command of yours that takes the same words as one of voxmacs's runs
  instead of it, and voxmacs warns of it, naming both.

  Commands on targets work as with Cursorless's public Talon API. The
  rule `voxmacs-target` is a target, said as voxmacs's actions say
  theirs, and `voxmacs-destination` is "to", "before" or "after" one.
  These take their values:

  | voxmacs | Cursorless |
  | --- | --- |
  | `(voxmacs-command ACTION TARGET)` | `user.cursorless_command` |
  | `(voxmacs-get-text TARGET)` | `user.cursorless_get_text` |
  | `(voxmacs-get-text-list TARGET)` | `user.cursorless_get_text_list` |
  | `(voxmacs-insert DESTINATION TEXT)` | `user.cursorless_insert` |
  | `(voxmacs-reformat TARGET FORMATTER)` | `user.cursorless_reformat` |
  | `(voxmacs-regions TARGET)` | |

  ACTION is a voxmacs action's words, such as "chuck", and FORMATTER a
  formatter's, such as "snake". `voxmacs-regions` gives a list of (BEG
  . END), one per target.

  ```elisp
  (phony-defun my-scout ("scout" (target voxmacs-target)) :interactive t
    (browse-url (concat "https://duckduckgo.com/?q="
                        (url-hexify-string (voxmacs-get-text target)))))
  (phony-defun my-shout ("shout" (target voxmacs-target)) :interactive t
    (dolist (region (voxmacs-regions target))
      (upcase-region (car region) (cdr region))))
  ```

  "shout air and blue bomb" upcases both tokens, as one command that
  "scratch that" undoes, however many edits it makes. A target that
  names nothing refuses the command. `(voxmacs-undo)` and
  `(voxmacs-redo)` do what "scratch that" and "redo that" do, as Talon's
  `edit.undo` and `edit.redo`.

  While voxmacs is phony's engine, phony-stdlib's `letter`, `digit`,
  `number` and `ordinal` are said with voxmacs's words ("air", "twenty
  three", "third"), unless you provide them yourself.
  cursorfree-phony.el's commands are said too, but most take voxmacs's
  words and would replace voxmacs's commands, so leave its module off
  and write the commands you miss on `voxmacs-target`.

  If you already use phony with Talon, turning on `voxmacs-mode` takes
  phony away from Talon: phony stops updating Talon's files, but Talon
  keeps the commands it already has and still runs them while it is
  open, so quit Talon too. To keep Talon instead, set this before
  `voxmacs-mode` turns on:

  ```elisp
  (setopt voxmacs-phony-engine nil)
  ```

  Talon then keeps your phony commands, and voxmacs hears only its own.
- In Python, Emacs Lisp, JavaScript, TypeScript, Go, Rust, C, C++,
  Java, Ruby, Lua, C#, CSS, HTML, Markdown, Kotlin, PHP, Scala, Elixir,
  R and SQL, and in their Org and Markdown code blocks,
  "math plus", "is equal", "put return", "type integer", "returns string",
  "is type integer", "funky get user", "funk print", "dot append",
  "import jason", "anno property", "raise value error", "self dot",
  "block comment" and snippets such as "snip if" type code.
  `voxmacs-define-language` adds a language, and
  `voxmacs-define-formatter` a formatter.
- `voxmacs-run-command`: type a command instead of speaking it.
- `voxmacs-help`: what to say for every action and command, with your
  renames and custom rows ([tome/docs/commands.md](tome/docs/commands.md) has the
  defaults). Each is also an Emacs command, `voxmacs-say-chuck` for
  "chuck", which C-x z repeats after you say it.
- `voxmacs-heard`: each phrase heard and how it went, linked to the
  command's documentation. The mode line shows the last phrase for a few
  seconds, what a command changed is highlighted, and a change out of
  view says which line it was on.
- "macro record" and "macro stop" record an Emacs keyboard macro of
  what you say and type; "again" repeats the last command, typed or
  spoken.
- `voxmacs-record-session`: record audio and events of a session, to turn a
  failure into a test clip.
- `voxmacs-check-microphone`: measure speech level, background noise and
  clipping while you talk for five seconds. Incant also measures its
  first five seconds and says if the microphone is quiet, clips or is
  noisy. Quiet and clipping speech is brought to a normal level unless
  `voxmacs-normalize-microphone` is nil.

### Differences from Cursorless and Talon

See [tome/docs/voxmacs-differences.md](tome/docs/voxmacs-differences.md).

## Layout

Three directories, each depending only on the ones after it:
- `tome/`: the command set, an Emacs package: the words, the actions and
  commands, hats, targets and scopes. `grammar/`: its vocabulary and
  conformance cases. `testdata/`: its scripts, session specs and the CI
  subset. `docs/`: its commands and differences. `test/`: ERT tests and a
  fake helper.
- `voxmacs/`: the Emacs package that connects phony to Incant, with no
  commands of its own. `test/`: ERT tests on a fixture command set.
- `incant/`: the Go module: `cmd/incant` (the engine), `cmd/bakeoff`
  (recognizer measurements), `cmd/testaudio` (test-set generator),
  `schema/` (the protocol and grammar schema), `base/` (the base
  vocabulary), `testdata/fixture/` (the grammar its tests use).
  `tools/`: `fetch-testdata/` (pinned downloads into
  `testdata/external/`, gitignored), `bakeoff/` (configs), `e2e/` (the
  end-to-end suite), `build-dist.sh`, `regression.sh`, `macos/`
  (`Incant.app`'s Info.plist, the script that makes the app and the
  check CI runs on it).

Each has `tools/check.sh`, its own checks; the top-level
`tools/check.sh` runs all three, then the regression and end to end
(`make check` runs it).

## Installing

Everything happens in Emacs (30+): no clone, build or shell commands.
hatty, cursorfree, multiple-cursors and phony (4.2.0 or later) come from
[MELPA](https://melpa.org/#/getting-started), so add it to your archives
first.

1. Install two packages from this repository with your package manager:
   `voxmacs`, which hears phony commands through Incant, and `tome`, the
   command set. Installed, Tome loads with voxmacs. For only your own
   `phony-defun` commands, install `voxmacs` alone.

   ```elisp
   ;; straight.el, with or without use-package
   (straight-use-package
    '(voxmacs :host github :repo "voxmacs/voxmacs" :files ("voxmacs/*.el")))
   (straight-use-package
    '(tome :host github :repo "voxmacs/voxmacs"
           :files ("tome/*.el" "tome/voxmacs-tutorial.*")))

   ;; elpaca
   (elpaca (voxmacs :host github :repo "voxmacs/voxmacs" :files ("voxmacs/*.el")))
   (elpaca (tome :host github :repo "voxmacs/voxmacs"
                 :files ("tome/*.el" "tome/voxmacs-tutorial.*")))

   ;; use-package with :vc (Emacs 30+)
   (use-package voxmacs :vc (:url "https://github.com/voxmacs/voxmacs" :lisp-dir "voxmacs"))
   (use-package tome :vc (:url "https://github.com/voxmacs/voxmacs" :lisp-dir "tome"))

   ;; package-vc
   (package-vc-install '(voxmacs :url "https://github.com/voxmacs/voxmacs" :lisp-dir "voxmacs"))
   (package-vc-install '(tome :url "https://github.com/voxmacs/voxmacs" :lisp-dir "tome"))
   ```

2. `M-x voxmacs-install-helper` downloads `incant` with its libraries for
   your platform (Linux x86_64, macOS Apple Silicon or Intel), checks it
   against the release's `SHA256SUMS` and unpacks it into
   `~/.emacs.d/voxmacs-helper/`. Then it runs `incant setup`, which
   downloads the models (about 440 MB) into Incant's data directory
   (`~/.local/share/incant/`), each checked against a SHA-256 pinned in
   `incant`, and approves this Emacs. It asks whether to add the
   optional dictation model (470 MB, 1 GB of memory). It needs `curl`
   and `tar`, which Linux and macOS have. Run it again after updating
   voxmacs to get the latest `incant`: the next `voxmacs-on` restarts
   the daemon on it, unless another client is connected.

3. `M-x voxmacs-tutorial`.

### Incant from the shell

These change what Incant trusts or hears, so no voice command or client
can run them:

- `incant allow` approves the client waiting, or `incant allow PATH` an
  executable. Incant hears for a client, and lets it record, mute or
  sleep, only once you approve it. It knows a client by the executable
  the OS names for it, not the name it gives. `incant setup` approves the
  Emacs it was run for, so you need this only for another Emacs build or
  program. `voxmacs-on` says when Incant has not approved this Emacs.
- `incant revoke PATH` takes an approval back, and `incant clients` lists
  approved and waiting clients.
- `incant status` shows the daemon's state, version, clients and
  grammars.
- `incant base` shows the words every client shares: the wake phrase,
  "sleep now", letters, numbers. `incant base wake hey computer` changes
  the wake phrase, `incant base rename air arch` a word, `incant base
  reset` goes back. `voxmacs-wake-phrase` and `voxmacs-spoken-forms`
  change the same words from Emacs.
- `incant setup -dictation` adds the dictation model later.

Its config is `~/.config/incant/config.json`, its log
`~/.cache/incant/daemon.log` (on macOS `~/Library/Application
Support/incant/config.json` and `~/Library/Caches/incant/daemon.log`). The log holds no words heard unless
`"debug": true` is set in the config. While Emacs reads a password,
Incant keeps what it hears out of its log, `incant status`, other
clients and recordings. A password prompt in `term` or `vterm` looks
like any other text to Emacs, so it is not covered.

### Linux

Incant records from the default input of PipeWire, PulseAudio or ALSA.
It needs no permission. It runs as a systemd user unit, `incant-daemon`,
where there is a user manager, so it stops when you log out. The Linux build needs glibc 2.35 or newer (Ubuntu
22.04, Debian 12, Fedora 36). Other platforms build from source (below).

### macOS

`voxmacs-install-helper` downloads with `curl`, so Gatekeeper does not
quarantine `incant`.

On macOS Incant's daemon is `Incant.app`, which the archive holds; voxmacs
runs `Incant.app/Contents/MacOS/incant connect`, which starts the app
through Launch Services. macOS asks once whether Incant may use the
microphone, naming Incant, whichever Emacs you run. The app quits when
you log out. An `incant` outside the app refuses to start a daemon,
since it would hold no microphone permission. The app is signed ad hoc,
so macOS asks again after each new build of it.

With `voxmacs-helper-transport` set to `stdio`, each Emacs runs `incant
stdio` of its own instead. macOS then gives the microphone to the app
that started Emacs, not to `incant`. That app needs
`NSMicrophoneUsageDescription` in its Info.plist, or macOS kills
`incant` without asking; `voxmacs-on` checks this first. Many Emacs
builds lack it, so `stdio` is not recommended on macOS.

| Emacs, with `stdio` | Works? |
|---|---|
| emacs-plus | yes, as shipped |
| GNU Emacs.app | only after adding the key and re-signing (`codesign --force --sign -`), outside `/Applications` |
| `emacs -nw` in a terminal | yes, but the terminal holds the permission, so every program run from it can record |
| Emacs daemon started by launchd | no: start it from a terminal |

If you answered the prompt wrongly, `tccutil reset Microphone
org.voxmacs.incant` (or the bundle id of Emacs's app, with `stdio`)
asks again. Incant, hearing only digital silence, reports `mic_silent`.

## Building and testing

```sh
incant/tools/fetch-testdata/fetch.sh  # models and datasets, several GB
incant/tools/build-dist.sh            # incant/dist/incant plus its shared libraries, and Incant.app on macOS
tools/check.sh                        # go vet/test, both ERT suites, regression, end to end
```

`make` is optional; `make check` only calls `tools/check.sh`.
`make anki` rewrites `tome/docs/voxmacs.apkg`, an Anki deck of the default
words, with [uv](https://docs.astral.sh/uv/).

Pushing a tag `v*` publishes a release (`.github/workflows/release.yml`).
`incant/tools/package-release.sh` builds the same archive locally, and
`incant/tools/smoke-dist.sh` checks that `incant/dist/` or an unpacked
archive decodes a clip on its own. Tests run `incant stdio`, never the daemon, so they
share nothing with the Incant you talk to.

## Dependencies

- [Emacs](https://www.gnu.org/software/emacs/) 30+, for built-in tree-sitter.
- [hatty.el](https://github.com/ErikPrantare/hatty.el): allocates and draws the hats.
- [cursorfree.el](https://github.com/ErikPrantare/cursorfree.el) (cursorfree-core only): the editing actions, such as take, chuck, bring, move and swap.
- [multiple-cursors.el](https://github.com/magnars/multiple-cursors.el): a cursor per target for lists and "every", as in "take air and bomb".
- [phony.el](https://github.com/ErikPrantare/phony.el): the grammar and
  user commands. voxmacs needs 4.2.0 or later, the first release with
  recognition engines. `voxmacs/tools/deps.sh` fetches it at a pinned commit.
- [Sherpa-ONNX Go bindings](https://github.com/k2-fsa/sherpa-onnx-go) (Apache-2.0):
  the recognizer, keyword spotter, VAD and the TTS used to make test audio.
- [malgo](https://github.com/gen2brain/malgo): microphone capture through
  [miniaudio](https://miniaud.io/), with nothing to install at build time.
- [Parakeet TDT 0.6B v2](https://huggingface.co/nvidia/parakeet-tdt-0.6b-v2)
  (NVIDIA, CC BY 4.0; int8 export by sherpa-onnx),
  optional: transcribes dictation. About 480 MB to download and 1 GB of
  memory. `incant connect -dictation-model none` turns it off
  (`voxmacs-helper-args`).
- [Silero VAD](https://github.com/snakers4/silero-vad) model: endpointing for the open-vocabulary and CTC modes,
  whose own trailing-blank endpoints cut commands short.
- [ffmpeg](https://ffmpeg.org/) (test tools only): decodes LibriSpeech FLAC.
- Python 3 (tests only): runs the fake helper for the bridge tests.

Test data, downloaded by `incant/tools/fetch-testdata/fetch.sh` and never
committed in full: [LibriSpeech](https://www.openslr.org/12) (speech and
spliced commands), [RIRs and noises](https://www.openslr.org/28)
(reverb), [ESC-50](https://github.com/karolpiczak/ESC-50) (noise, CC
BY-NC, test use only),
[Speech Commands](https://www.tensorflow.org/datasets/catalog/speech_commands)
(negatives), and the
[Sherpa-ONNX TTS models](https://k2-fsa.github.io/sherpa/onnx/tts/) that
synthesize command audio.

## License

AGPL-3.0-or-later (`LICENSE`), as hatty.el, cursorfree.el and phony.el
require.
Release archives also carry the licenses of the bundled libraries and
models (`THIRD_PARTY_NOTICES.md`).
