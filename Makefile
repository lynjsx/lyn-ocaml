# Lyn OCaml: make, make test, make install PREFIX=$HOME/.local
PREFIX ?= /usr/local
DEMOS  := site kanban roster coop
LYNO   := _build/default/bin/main.exe

.PHONY: all test check-demos demo-tests install clean runtime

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

check-demos: all
	@bad=; for d in $(DEMOS); do $(LYNO) check examples/$$d || bad="$$bad $$d"; done; \
	if [ -n "$$bad" ]; then echo "Failed:$$bad"; exit 1; fi

# bin/lyno, and beside it lib/lyn_ocaml: the library that apps are compiled with
install: all
	dune install --prefix "$(PREFIX)"

# After a change in runtime/*.js: npm install first
runtime:
	node runtime/build.mjs

clean:
	dune clean
	rm -rf examples/*/.lyn-cache examples/*/dist
