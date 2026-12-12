

.PHONY: anki check dist

check:
	tools/check.sh

dist:
	incant/tools/build-dist.sh

anki:
	uv run tome/tools/anki.py
