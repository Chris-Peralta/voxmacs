# How words are selected

voxmacs recognizes whole commands against a fixed grammar, so a word is
only as good as how often the recognizer hears it right. Words are picked
by measurement, not by taste.

## Start from the defaults

A new command takes Cursorless's word. Where Cursorless has nothing,
Talon's community word is used. Where the two disagree, Cursorless wins.
Emacs's own name is the fallback when neither covers the command.

## Measure

Commands using the word are sampled from the grammar, so each word is
heard in real commands, not alone. Several synthetic voices read them,
and the clips are played to the chosen recognizer in three conditions:
clean, reverb and noise at 20 dB, with a few dozen clips per word. A clip
counts as right when the right command comes out.

## Replace only weak words

A word that scores low, or is heard as another command, gets a candidate
round: two or more replacements rendered with the same voices and noise
as the current word, so the comparison is paired. A replacement must win
clearly. A difference of a few clips is noise, and the default stays.

When choosing candidates:

- Prefer two words to one short word; the recognizer has more to match.
- Avoid words whose ending carries the meaning, since endings get
  dropped.
- Write a word the way the recognizer writes it ("sub section", not
  "subsection").
- Avoid words that sound like another word allowed in the same place. A
  test fails when two slots that can appear in the same position share
  a word.
- Prefer one syllable for words said often, such as the alphabet.

## Recheck

- When the recognizer model changes, changed words are measured against
  their defaults again. A word that only ties stays as it is, since
  renaming means regenerating every test set that says it.
- A word that synthetic voices might mispronounce is checked on a real
  voice before it is dropped.
- Every word that differs from Cursorless or Talon is listed in
  [voxmacs-differences.md](voxmacs-differences.md).

## How to run it

Commands run from `incant/`, beside Tome. Fetch the test data first
(`incant/tools/fetch-testdata/fetch.sh`). Rendering and bake-offs are heavy:
run one at a time, with the default workers.

### 1. Measure the current words

Add a line to `tome/testdata/sets.json` with a `sample` listing the slot
entries to measure, then write and render it:

```json
{"name": "edits7", "covers": "the new lookup words, sampled",
 "sample": {"entries": {"lookup": ["find", "occur"]}, "per_entry": 6, "fill": "mode-words.json"}}
```

```sh
go run ./cmd/testaudio edits7-script
go run ./cmd/testaudio edits7-tts
go run ./cmd/bakeoff -config "$(cat tools/bakeoff/chosen)" \
  -set edits7-tts -conditions clean,reverb,snr20 -tag edits7 \
  -slots ../tome/testdata/mode-words.json -emacs-commands ../tome/testdata/emacs-commands.txt
go run ./cmd/bakeoff -report-tag edits7 report
```

The report prints accuracy per set and condition, and the summary JSON
in `incant/testdata/external/bakeoff/` has `word_error_rates`, the share of
each word's clips that went wrong. Look at what a weak word was heard
as in the results JSONL.

### 2. Measure candidates

Keep candidate rounds out of the repo, in a scratch directory:

1. Copy `grammar/vocabulary.json` there and add the candidates as
   entries of the same slot as the current word.
2. Write a script with the same commands as the weak word's clips, once
   per candidate with the word swapped (`{"seed": ..., "commands":
   [{"id": 1, "text": "find air", "vocabulary": "awake"}, ...]}`).
3. Render it and run it against the scratch grammar:

```sh
go run ./cmd/testaudio -script SCRATCH/cands.json -set cands-tts render
go run ./cmd/bakeoff -config "$(cat tools/bakeoff/chosen)" \
  -grammar SCRATCH/vocabulary.json -set cands-tts \
  -conditions clean,reverb,snr20 -tag cands \
  -slots ../tome/testdata/mode-words.json -emacs-commands ../tome/testdata/emacs-commands.txt
```

Screen false commands with the new words on negatives (minutes, the
same clips every run):

```sh
go run ./cmd/bakeoff -config "$(cat tools/bakeoff/chosen)" \
  -grammar SCRATCH/vocabulary.json -set negatives -asleep none -sample 0.25 \
  -tag neg-cands -slots ../tome/testdata/mode-words.json
```

### 3. Rename

1. Change the word in `tome/voxmacs-vocabulary.el`, run
   `tome/tools/phony-export.sh`, and add or update a case in
   `tome/grammar/conformance.json`.
2. If the word names an action or command, rename its
   `voxmacs-define-action` or `voxmacs-define-command` to the new words,
   then run `tome/tools/docs.sh`.
3. Update [voxmacs-differences.md](voxmacs-differences.md) when the word
   now differs from Cursorless or Talon, or no longer does.
4. Regenerate the audio that says the word: `testaudio NAME-script` and
   `NAME-tts` for each affected set, then `spliced`, `sessions` and
   `subset`.
5. Run `incant/tools/regression.sh --update`, then `tools/check.sh` on an idle
   machine.
