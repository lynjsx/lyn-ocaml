# Lyn OCaml: make, make test, make install PREFIX=$HOME/.local
PREFIX ?= /usr/local
DEMOS  := site kanban roster coop
LYNO   := _build/default/bin/main.exe

.PHONY: all test check-demos demo-tests install clean runtime coverage

all:
	dune build

# Every suite runs, and the names of those that failed stand at the end. Needs Node 22 or later, and Chrome for
# those that open pages. CHROME=path names another browser.
test: all
	@bad=; for t in $(wildcard tests/test_*.mjs); do \
		echo "== $$t"; node $$t || bad="$$bad $$t"; done; \
	for d in $(DEMOS); do if [ -d examples/$$d/tests ]; then \
		echo "== examples/$$d"; $(LYNO) test examples/$$d || bad="$$bad examples/$$d"; fi; done; \
	if [ -n "$$bad" ]; then echo "Failed:$$bad"; exit 1; fi; echo "Every suite passed"

# Line coverage of the whole suite, for working on Lyn only (opam install bisect_ppx ocamlfind): the library and
# lyno are built with bisect_ppx, and LYN_LINK links its runtime into the apps the tests build. Each run has a
# folder of its own in _coverage/. A live demo's page is drawn by a program that may write no file: what it runs
# isn't measured, and BISECT_SILENT keeps bisect_ppx from ending it for that. tests/coverage.mjs says what ran, and
# fails below COVERAGE_MIN_LIBRARY or COVERAGE_MIN_CHANGED (the lines changed since main).
COVERAGE := _coverage/$(shell date +%Y%m%d-%H%M%S)
coverage:
	dune build --instrument-with bisect_ppx
	mkdir -p $(COVERAGE)
	@export LYN_LINK="$$(ocamlfind query -r -predicates native -format '-I %d %a' bisect_ppx.runtime | grep -v -e ' unix' -e ' threads' | tr '\n' ' ')" \
		BISECT_FILE="$(CURDIR)/$(COVERAGE)/bisect" BISECT_SILENT=YES; echo "LYN_LINK=$$LYN_LINK"; \
	bad=; for t in $(wildcard tests/test_*.mjs); do \
		echo "== $$t"; node $$t || bad="$$bad $$t"; done; \
	for d in $(DEMOS); do if [ -d examples/$$d/tests ]; then \
		echo "== examples/$$d"; $(LYNO) test examples/$$d || bad="$$bad examples/$$d"; fi; done; \
	bisect-ppx-report summary --coverage-path $(COVERAGE); \
	node tests/coverage.mjs $(COVERAGE) --lines --points || bad="$$bad coverage"; \
	if [ -n "$$bad" ]; then echo "Failed:$$bad"; exit 1; fi

check-demos: all
	@bad=; for d in $(DEMOS); do $(LYNO) check examples/$$d || bad="$$bad $$d"; done; \
	if [ -n "$$bad" ]; then echo "Failed:$$bad"; exit 1; fi

# bin/lyno, and beside it lib/lyn_ocaml: the library that apps are compiled with
install: all
	dune install --prefix "$(PREFIX)"
	@case ":$$PATH:" in *":$(PREFIX)/bin:"*) ;; *) echo; echo "Next, and in ~/.profile or ~/.zprofile:"; echo; echo "  export PATH=\"$(PREFIX)/bin:\$$PATH\"";; esac

# After a change in runtime/*.js: npm install first
runtime:
	node runtime/build.mjs

clean:
	dune clean
	rm -rf examples/*/.lyn-cache examples/*/dist
