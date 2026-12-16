# Advent of Code 2017 - Roc

Solutions live in `days/dayDD.roc`; shared helpers in `aoc/Aoc.roc`.
Everything runs through `just` recipes (see `justfile`), which call the
system `roc` nightly and `scripts/aoc.sh`.

## Daily workflow

```sh
just new 3              # days/day03.roc from the template, fetch input, extract the example
just view 3             # read the puzzle in the terminal
just example 3 [N]      # (re)extract example N via aichat into input/day03.example[N].txt
just day 3 -e           # run both parts on the example
just day 3              # run on the real input (input/day03.txt)
just day 3 -p 2         # just part 2
just submit 3 1 1234    # submit part 1
```

Input and example fetching go through the shared `../scripts/aoc-fetch.sh`
(used by every year): the real input via the rust [`aoc`](https://crates.io/crates/aoc-cli)
CLI, the example by piping the puzzle markdown through `aichat` (default model
from its config; override with `$AOC_AICHAT_MODEL`). Check the extracted
example against the puzzle, since an LLM can get it wrong.

Other runner flags: `-e N` uses `input/day03.exampleN.txt`, `-i FILE` uses any file.
`just build-day 3` compiles an optimized binary to `build/day03`; `just all` runs every day.

## Writing a day

```roc
part1 : Str -> Result Str Str
part1 = \input ->
    ns = ints(input)

    Ok(Num.to_str(List.sum(ns)))

main! : List Arg => Result {} [Exit I32 Str]_
main! = \args ->
    run!({ day: 3, part1: part1, part2: part2 }, args)

    Ok({})
```

Each day is a small app with the same pinned `basic-cli 0.20.0` platform header
(the template carries it; don't touch the URL). Parts are pure
`Str -> Result Str Str` — an `Err` message is printed in red; `as_msg` style
conversion is up to you (`Inspect.to_str` works on any error value). `run!`
handles the flags, input reading, timing and coloured output.

`aoc/Aoc.roc` helpers: `lines`, `blocks` (split on blank lines), `words`,
`ints` (every signed integer in the text), `line_ints`; `Point` with `p`,
`add`, `manhattan`, `dirs4/8`, `neighbors4/8`; `Grid` with `grid`, `grid_get`,
`in_bounds`, `grid_find_all`.

## Shared utilities

```sh
just util search        # appends a `search` placeholder to aoc/Aoc.roc and exports it
```

Replace the placeholder with your helpers (BFS, memo tables, math, ...).
Every day imports the whole `Aoc` module, so anything in the module list is
available immediately.

## Roc notes (nightly d73ea109, Sep 2025)

- **Header syntax**: this nightly predates the `app { provides: [...] }` form;
  days use the old `app "dayNN" packages { pf: ... } imports [...] provides [main!] to pf`
  header, and `main! : List Arg => Result {} [Exit I32 Str]_`.
- **Flat imports**: Roc resolves `imports [Aoc]` relative to the day file's
  directory, so `days/Aoc.roc` is a symlink to `../aoc/Aoc.roc` (created by
  `just new`). Never edit `days/Aoc.roc` directly.
- **Data-first arguments**: stdlib functions take the data first —
  `List.map(list, fn)`, `Str.split_on(text, delim)`.
- **Booleans are opaque**: use `Bool.true`/`Bool.false` and `if`, not
  `when b is True ->`.
- **No open unions through bang-defs**: this nightly's monomorphizer panics
  or hangs when a flexible error union (`Result Str _`) is threaded through
  generic bang-defs, which is why parts use the concrete `Result Str Str` and
  the runner's bang-defs return `{}`.
- **Compiled artifacts go to `build/` only**: `just day N` compiles to
  `build/dayNN` and runs it from there; `days/` stays sources-only (plain
  `roc run days/dayNN.roc` would drop a `dayNN` binary next to the source).
- `roc build` compiles on every invocation (~seconds); the platform tarball is
  cached in `~/.cache/roc/packages` after the first build.

## aoc CLI

The rust `aoc` CLI (crates.io `aoc-cli`) reads the session cookie from
`~/.adventofcode.session`. The fetch script always passes `-s` explicitly: a
stale `ADVENT_OF_CODE_SESSION` env var would otherwise take precedence inside
`aoc` and break authenticated downloads.

Differences from 2026's Mojo `aocli`: `view` renders markdown (no colours),
`submit` takes the part explicitly (`aoc submit <part> <answer>`), and puzzle
files are markdown, not HTML.
