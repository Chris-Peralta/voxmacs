

.PHONY: anki check dist

check:
	tools/check.sh

dist:
	tools/build-dist.sh

anki:
	uv run tools/anki.py
