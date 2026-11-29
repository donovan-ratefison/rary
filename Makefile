EMACS ?= /home/donovan/apps/emacs-canvas/bin/emacs
CARGO = CARGO_BUILD_JOBS=4 nice -n 10 cargo

.PHONY: build test bench-render demo bench

build:
	$(CARGO) build --release
	cp target/release/library_core.so rary-core.so.tmp
	mv -f rary-core.so.tmp rary-core.so

test: build
	$(CARGO) test --release
	$(EMACS) -Q --batch -L . -L test $(foreach f,$(wildcard test/*-test.el),-l $(f)) -f ert-run-tests-batch-and-exit

bench-render:
	$(CARGO) run --release --example bench
	$(CARGO) run --release --example gallery

demo: build
	$(EMACS) -Q -L . -l rary.el -l rary-text.el -l rary-file.el -f rary-demo

bench: build
	$(EMACS) -Q -L . -l rary.el --eval "(setq rary-bench-exit t)" -f rary-bench
