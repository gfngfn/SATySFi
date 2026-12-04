PREFIX=/usr/local
LIBDIR=$(PREFIX)/share/satysfi
SATYSFI=satysfi
SAPHE=saphe
BINDIR=$(PREFIX)/bin

.PHONY: all test test-packages promote-package-locks promote-integration-test-locks update-ci-cache clean install uninstall

all:
	dune build

test:
	dune runtest

test-packages:
	./check-packages.sh

promote-package-locks:
	./promote-lock-of-packages.sh

promote-integration-test-locks:
	(cd demo; make promote)
	(cd doc; make promote)
	(cd tests; make promote)

update-ci-cache:
	./update-default-registry-commit-hash-file.sh

clean:
	dune clean

install:
	dune install --bindir=$(BINDIR)

uninstall:
	dune uninstall --bindir=$(BINDIR)
