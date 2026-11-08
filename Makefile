

.PHONY: check dist

check:
	tools/check.sh

dist:
	tools/build-dist.sh
