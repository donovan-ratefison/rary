EMACS ?= /home/donovan/apps/emacs-canvas/bin/emacs
CARGO = CARGO_BUILD_JOBS=4 nice -n 10 cargo

.PHONY: build test bench-render demo bench showcase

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

org-demo: build
	$(EMACS) -Q -L . -l rary-org -f rary-org-demo

# Compile on each run and delete the .elc files at the end: a stale
# .elc file never hides a newer .el file.
showcase: build
	$(EMACS) -Q --batch -L . -f batch-byte-compile rary.el rary-showcase.el
	$(EMACS) -Q -mm -L . --eval "(setq load-prefer-newer t inhibit-startup-screen t)" \
	  --eval "(progn (tool-bar-mode -1) (menu-bar-mode -1) (scroll-bar-mode -1) (load-theme 'modus-operandi t))" \
	  -l rary-showcase --eval "(run-with-timer 1 nil #'rary-showcase)"; \
	  rm -f rary.elc rary-showcase.elc

bench: build
	$(EMACS) -Q -L . -l rary.el --eval "(setq rary-bench-exit t)" -f rary-bench

live-demo: build
	$(EMACS) -Q -L . -l rary-live -f rary-live-demo
