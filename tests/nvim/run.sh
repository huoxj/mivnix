#!/usr/bin/env bash
# Load a generated plugins.lua in a throwaway Neovim with a throwaway XDG dir,
# so it can never touch the real config.
set -euo pipefail

OUT=${1:?usage: run.sh <generated-plugins.lua>}
OUT=$(realpath "$OUT")
LAZY=${MIVNIXL_LAZY:-$HOME/.local/share/nvim/lazy/lazy.nvim}

if [ ! -d "$LAZY" ]; then
  echo "harness: lazy.nvim not found at $LAZY" >&2
  echo "harness: set MIVNIXL_LAZY to point at a lazy.nvim checkout" >&2
  exit 1
fi

T=$(mktemp -d)
trap 'rm -rf "$T"' EXIT
mkdir -p "$T"/{config,data,state,cache}

XDG_CONFIG_HOME=$T/config \
XDG_DATA_HOME=$T/data \
XDG_STATE_HOME=$T/state \
XDG_CACHE_HOME=$T/cache \
MIVNIXL_OUT=$OUT \
MIVNIXL_LAZY=$LAZY \
  nvim --headless -u "$(dirname "$0")/init.lua" -c 'qa!' 2>&1
