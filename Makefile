.DEFAULT_GOAL := check

# libgmp-dev is missing on this box; ~/.local/lib/libgmp.so points at the runtime lib.
export LIBRARY_PATH := $(HOME)/.local/lib:$(LIBRARY_PATH)

EXAMPLES := $(wildcard examples/*.mnx)

build:
	cabal build -v0

gen: build
	@mkdir -p generated
	cabal run -v0 mivnixl -- build examples/hello.mnx

load: gen
	tests/nvim/run.sh generated/plugins.lua

examples: build
	@set -e; for f in examples/*.mnx; do \
	  cabal run -v0 mivnixl -- build $$f --out /tmp/mivnixl-example.lua >/dev/null \
	    || { echo "FAILED: $$f"; exit 1; }; \
	done
	@set -e; for f in examples/bad/*.mnx; do \
	  if cabal run -v0 mivnixl -- build $$f --out /tmp/mivnixl-bad.lua >/dev/null 2>&1; then \
	    echo "SHOULD HAVE FAILED: $$f"; exit 1; \
	  fi; \
	done
	@echo "examples ok"

check: examples load

clean:
	rm -rf dist-newstyle generated

.PHONY: build gen load check examples clean
