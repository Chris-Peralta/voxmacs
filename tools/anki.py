# /// script
# requires-python = ">=3.9"
# dependencies = ["genanki==0.13.1"]
#
# [tool.uv]
# exclude-newer = "2026-11-30T00:00:00Z"
# ///
"""Writes an Anki deck of the default spoken forms: run `make anki`."""

import html
import json
import os
import subprocess
import sys

import genanki

ROOT = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
MODEL_ID = 1764501001
DECK_ID = 1764501002
EXAMPLE = "get user ID"
KINDS = {"Actions": "Action", "Commands": "Command"}

MODEL = genanki.Model(
    MODEL_ID,
    "voxmacs",
    fields=[{"name": "Prompt"}, {"name": "Say"}, {"name": "Kind"}],
    templates=[{
        "name": "Recall",
        "qfmt": '<div class="kind">{{Kind}}</div><div class="prompt {{Kind}}">{{Prompt}}</div>',
        "afmt": '{{FrontSide}}<hr id="answer"><div class="say {{Kind}}">{{Say}}</div>',
    }],
    # Kind names a class, so the fields stay plain text.
    css="""
.card { font-family: sans-serif; font-size: 22px; text-align: center; }
.kind { font-size: 14px; color: #888; }
.say { font-weight: bold; }
.prompt.Letter, .prompt.Symbol, .prompt.Typed, .prompt.Formatter,
.say.Action, .say.Command { font-family: monospace; }
""",
)

ELISP = f"""
(progn
  (require 'json)
  (princ (json-encode
          (list (cons "symbols" voxmacs-symbols)
                (cons "typed" voxmacs-typed)
                (cons "formatters"
                      (mapcar (lambda (f) (cons f (voxmacs-dictate-format f {json.dumps(EXAMPLE)})))
                              (voxmacs-dictate-formatters)))))))
"""


def elisp_tables():
    out = subprocess.run(
        [os.environ.get("EMACS", "emacs"), "-Q", "-batch", "-L", os.path.join(ROOT, "lisp"),
         "-l", "voxmacs-dictate", "--eval", ELISP],
        check=True, capture_output=True, text=True)
    return json.loads(out.stdout)


def field(text):
    """TEXT as Anki stores a field's plain text."""
    return html.escape(text, quote=False)


def literal(text):
    return field(text.replace("\n", "↵").replace(" ", "␣"))


def command_rows():
    """(section, say, does) for each table row of docs/commands.md."""
    section = None
    with open(os.path.join(ROOT, "docs", "commands.md"), encoding="utf-8") as f:
        for line in f:
            if line.startswith("## "):
                section = line[3:].strip()
            elif line.startswith("| `"):
                if section not in KINDS:
                    sys.exit(f"docs/commands.md: a table under {section!r}, not one of {list(KINDS)}")
                say, does = [c.strip() for c in line.strip().strip("|").split(" | ", 1)]
                yield section, say, does


def notes():
    with open(os.path.join(ROOT, "grammar", "vocabulary.json"), encoding="utf-8") as f:
        letters = json.load(f)["letters"]
    for word, letter in letters.items():
        yield "Letter", literal(letter), field(word), word
    tables = elisp_tables()
    for word, char in tables["symbols"].items():
        yield "Symbol", literal(char), field(word), word
    for word, text in tables["typed"].items():
        yield "Typed", literal(text), field(word), word
    words = {}
    for word, text in tables["formatters"].items():
        words.setdefault(text, []).append(word)
    # Formatters that write the same text share a card, keyed by the text.
    for text, same in words.items():
        yield "Formatter", literal(text), field(" or ".join(f"{w} {EXAMPLE}" for w in same)), text
    for section, say, does in command_rows():
        yield KINDS[section], field(does), field(say.strip("`")), say


def main():
    path = sys.argv[1] if len(sys.argv) > 1 else os.path.join(ROOT, "docs", "voxmacs.apkg")
    deck = genanki.Deck(DECK_ID, "voxmacs")
    for kind, prompt, say, key in notes():
        deck.add_note(genanki.Note(
            model=MODEL, fields=[prompt, say, kind],
            guid=genanki.guid_for(kind, key), tags=[kind.lower()]))
    os.makedirs(os.path.dirname(os.path.abspath(path)), exist_ok=True)
    genanki.Package(deck).write_to_file(path)
    print(f"{path}: {len(deck.notes)} cards")


if __name__ == "__main__":
    main()
