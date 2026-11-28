EMACS ?= /home/donovan/apps/emacs-canvas/bin/emacs
CARGO = CARGO_BUILD_JOBS=4 nice -n 10 cargo

.PHONY: build test bench-render demo bench

build:
	$(CARGO) build --release
	cp target/release/libcanvas_graph_core.so canvas-graph-core.so

test:
	$(CARGO) test --release

bench-render:
	$(CARGO) run --release --example bench

demo: build
	$(EMACS) -Q -L . -l canvas-graph.el -f canvas-graph-demo

bench: build
	$(EMACS) -Q -L . -l canvas-graph.el --eval "(setq canvas-graph-bench-exit t)" -f canvas-graph-bench
