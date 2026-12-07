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

check: load

clean:
	rm -rf dist-newstyle generated

.PHONY: build gen load check clean
