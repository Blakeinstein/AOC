# Advent of Code 2026 - Mojo

Solutions live in `days/dayDD.mojo`; shared helpers in the `aoc/` package.
Everything runs through [pixi](https://pixi.sh) (Mojo 1.2 from the Modular channel).

## Daily workflow

```sh
pixi run new 3              # days/day03.mojo from the template, fetch input, extract the example
pixi run cli view -d 3      # read the puzzle in the terminal
pixi run example 3 [N]      # (re)extract example N via aichat into input/day03.example[N].txt
pixi run day 3 -e           # run both parts on the example
pixi run day 3              # run on the real input (input/day03.txt)
pixi run day 3 -p 2         # just part 2
pixi run cli submit 1234 -d 3   # submit (part auto-detected)
```

`example` sends the puzzle HTML to `aichat` (default model from its config; override with
`$AOC_AICHAT_MODEL`). Check the result against the page, since an LLM can get it wrong.

Other runner flags: `-e N` uses `input/day03.exampleN.txt`, `-i FILE` uses any file.
`pixi run build-day 3` compiles an optimized binary to `build/day03`; `pixi run all` runs every day.

## Writing a day

```mojo
from aoc import *

def part1(input: Input) raises -> String:
    var grid = Grid(input.text)
    var start = grid.find("S").value()
    ...
    return String(answer)
```

`Input` helpers: `.text`, `.lines()`, `.blocks()` (split on blank lines), `.ints()`,
`.line_ints()`, `.bytes()`; plus `ints_in(s)` for any string.
`Grid`: `grid[p]`, `grid.get(p, default)`, `in_bounds`, `find`, `find_all`, `points`, printable.
`Point`: `+ - *`, `manhattan`, `rot_cw/rot_ccw`, `neighbors4/8`; `UP RIGHT DOWN LEFT`, `dirs4()`, `dirs8()`.

## Shared utilities

```sh
pixi run util search        # creates aoc/search.mojo and adds `from .search import *` to aoc/__init__.mojo
```

Replace the placeholder with your helpers (BFS, memo tables, math, ...). Every day already does
`from aoc import *`, so anything public in the new module is available immediately. Prefix a name
with `_` to keep it private to the module.

## aocli (Mojo port)

`aocli/` is a Mojo port of [DaltonSW/aocgo's `aocli`](https://github.com/DaltonSW/aocgo/tree/main/cmd/aocli).
`pixi run cli <command>` builds it to `build/aocli` on first use.

| command | |
|---|---|
| `get [-o FILE]` | download input (default `input/dayDD.txt` when `input/` exists) |
| `view [--no-pager] [-f page.html]` | render the puzzle with colours, paged through `less` when long |
| `submit <answer> [-p 1\|2]` | submit; refuses repeats, answers outside known too-high/too-low bounds, and submits during a lockout |
| `reload` | re-download page + input, bypassing the cache |
| `user [--clear]` | stars per year (`--clear` deletes the local cache) |
| `leaderboard -l ID` | private leaderboard (`-d N` for per-day times); cached for 15 min as AoC requests |
| `new [-b base] [-o out]` | copy a template, filling `{{DAY}}` / `{{YEAR}}` |
| `health`, `version`, `help` | |

Year and day come from `-y/-d`, else from the path (`.../2026/7/`, `.../day07...`), else today's date in December.

Setup: put your `session` cookie in `~/.config/aocgo/session.token` (or `$AOC_SESSION_TOKEN`).
This is the same location the Go `aocli` uses, so both share it. Set `$AOC_USER_AGENT` to
something with your contact details, as AoC asks automated tools to. Cache: `~/.cache/aocli-mojo/`.

Differences from the Go version: no TUI viewport (it uses `less -R` instead), no self-updater, and
`leaderboard` targets private boards because the global leaderboard was removed in 2025.
HTTP/JSON go through CPython's stdlib via Mojo's Python interop; the rest is plain Mojo.
