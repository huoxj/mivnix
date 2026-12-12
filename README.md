# mivnixl

> A lazy, type-checked configuration language for Neovim. It compiles `.mnx` files
> into a `plugins.lua` that lazy.nvim loads. Written in Haskell.

## Motivation

lazy.nvim configures plugins with plain Lua tables.

```lua
return {
  'akinsho/bufferline.nvim',
  dependencies = { 'nvim-tree/nvim-web-devicons', 'moll/vim-bbye' },
  opts = { close_command = 'Bdelete! %d' },
}
```

That works well enough for a small setup, but the config is a dynamic, untyped
blob where the last module to load wins. Nothing checks it before Neovim starts,
so a typo shows up as `attempt to index nil`, with a stack trace pointing at the
plugin manager. A shared `opts` fragment gets silently overwritten by whichever
module loads last, and the same `offsets` table ends up copy-pasted into five
files.

Nix has lazy recursive records and structured merge. Nickel has static types,
contracts, and type classes with coherence checks. Both solve roughly these
problems in their own domains, so this project borrows the mechanisms and points
them at lazy.nvim.

It is also the final project for DIPL (Design and Implementation of Programming
Languages) at NJU. As for which ones made the cut (compile-time
dictionaries, orphan and overlap checks, blackholing), that was mostly for fun.

## Features

- Lazy evaluation. Every binding is a thunk (`Pending | InProgress | Done`)
  that gets forced only when someone demands it. `let` is recursive, so a
  config can use a value defined further down the file.
- Cycle detection. Forcing a thunk that is already being forced means a
  blackhole, and the error prints the whole reference ring with line numbers.
- Structured merge. `//` merges records field by field and reports a leaf
  conflict with the field path and both source spans, while `//?` patches
  with the right side winning.
- Lua backend. Values lower into a lazy.nvim spec list, `repo` becomes `url`,
  keys get sorted, and `plugins.lua` stays pure data.
- Bidirectional type checking for record literals and function bodies, with
  unification, occurs check and let-generalisation.
- Type classes, where a class compiles to a dictionary type and an instance
  to a dictionary value. Constraints become arguments at compile time and
  disappear from the output.
- Coherence, rejecting orphan and overlapping instances.

## Example

lazy.nvim today:

```lua
return {
  'akinsho/bufferline.nvim',
  dependencies = { 'nvim-tree/nvim-web-devicons', 'moll/vim-bbye' },
  opts = {
    numbers = function(opts) return string.format('%s', opts.ordinal) end,
    close_command = 'Bdelete! %d',
    offsets = {
      filetype = 'neo-tree',
      text = 'Sidebar',
      highlight = 'Directory',
      separator = true,
      text_align = 'left',
    },
  },
}
```

The same plugin in mivnixl:

```
let
  # a shared fragment, merged instead of copy-pasted
  sidebar = {
    filetype = "neo-tree",
    text = "Sidebar",
    highlight = "Directory",
    separator = true,
    text_align = "left",
  };
in
{
  bufferline = {
    repo = "akinsho/bufferline.nvim",
    dependencies = ["nvim-tree/nvim-web-devicons", "moll/vim-bbye"],
    opts = {
      numbers = fn(o) => text(o.ordinal),
      close_command = "Bdelete! %d",
      offsets = sidebar,
    },
  },
}
```

A per-machine override stays local without destroying the default:

```
{ bufferline = defaults //? { opts = { offsets = { text = "Buffers" } } } }
```

## Architecture

```
.mnx ──parse──▶ AST ──infer / solve──▶ Core ──lower──▶ plugins.lua ──▶ lazy.nvim
```

The compiler is written in Haskell (GHC 9.x, cabal, parsec, containers) and keeps
two IRs. The AST carries source spans; Core carries explicit dictionary
applications.

Thunks are an expression, an environment and a cell. The cell is the memo table,
so sharing costs nothing and recursive `let` is just knot-tying. Merge takes two
already-computed values plus the spans they came from, which is why a conflict can
name `opts.window.width` instead of dumping the whole record. Lowering sorts keys
and translates the handful of lazy.nvim field names that differ, so the generated
diff stays stable.

Tests compile every example and load the output in a headless Neovim running on
throwaway `XDG_*` directories, so nothing ever touches a real config. `make check`
runs the examples and the load.

```sh
cabal build
cabal run mivnixl -- build examples/hello.mnx    # -> generated/plugins.lua
cabal run mivnixl -- check examples/bad/cycle.mnx
make check
```

## Notes

Written for a course and for fun. Some things are deliberately out of scope, so
it is not a tool you should adopt for a real config yet. There is no Nix syntax
compatibility, no builder integration, no hot reload, only one host backend, and
no row polymorphism or user-defined ADTs.

If that niche turns out to be worth someone's time, the host-specific part is
already isolated in `Lower` and the pipeline is small enough to refactor into
something usable.
