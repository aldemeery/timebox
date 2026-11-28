# Copr's "make srpm" method runs: make -f .copr/Makefile srpm outdir=<dir> spec=<path>
sources := $(shell mktemp -d)

.PHONY: srpm
srpm:
	command -v spectool >/dev/null || dnf -y install rpmdevtools
	spectool -g -C $(sources) $(spec)
	rpmbuild -bs --define "_sourcedir $(sources)" --define "_srcrpmdir $(outdir)" $(spec)
