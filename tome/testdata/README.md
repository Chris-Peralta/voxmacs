# Test data

## Committed here

- `sets.json`: the generated command sets and what each covers.
  `testaudio NAME-script` writes `NAME-script.json` (seed 20261107);
  `testaudio NAME-tts` renders it under `external/sets/`. Scripts stay
  as committed once measured.
- `sessions/`: hand-written end-to-end scenarios (steps, pinned hats,
  expected buffer and states) and their fixture text. `testaudio sessions`
  renders them to audio.
- `ci/`: the small audio subset for CI (see below).

## Downloaded (testdata/external, gitignored)

`tools/fetch-testdata/fetch.sh` fetches these with pinned SHA-256 sums.

| Source | Use | License |
|---|---|---|
| Sherpa-ONNX TTS: kokoro-multi-lang-v1_0, kitten-nano-en-v0_8-int8 | synthetic commands, 24 voices | Apache-2.0 |
| LibriSpeech test-clean, dev-clean, train-clean-100 (OpenSLR 12) | spliced commands, continuous-speech negatives, session conversation | CC BY 4.0 |
| LibriSpeech word alignments (CorentinJ/librispeech-alignments, via the Holger1997 Hugging Face mirror) | word boundaries for splicing | no license file: used locally, never redistributed |
| Speech Commands v0.02 | isolated-word negatives | CC BY 4.0 |
| RIRS_NOISES (OpenSLR 28) | room impulse responses and point-source noises | Apache-2.0; point-source noises are public domain (Freesound) |
| ESC-50 | environmental noise | CC BY-NC 3.0: test use only, never committed |

## CI subset attribution

Clips in `ci/` are made from Sherpa-ONNX TTS output (Apache-2.0),
RIRS_NOISES point-source noises (public domain), and LibriSpeech
(CC BY 4.0, Vassil Panayotov, Guoguo Chen, Daniel Povey and Sanjeev
Khudanpur, "LibriSpeech: an ASR corpus based on public domain audio
books", ICASSP 2015). No ESC-50 audio is committed.
