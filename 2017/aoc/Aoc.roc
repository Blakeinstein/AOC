module [
    run!,
    lines,
    blocks,
    words,
    ints,
    line_ints,
    Point,
    p,
    add,
    manhattan,
    dirs4,
    dirs8,
    neighbors4,
    neighbors8,
    Grid,
    grid,
    grid_get,
    in_bounds,
    grid_find_all,
]

import pf.Stdout exposing [line!]
import pf.Arg exposing [Arg, display]
import pf.File exposing [read_utf8!]
import pf.Utc exposing [now!, to_nanos_since_epoch]

## ─────────────────────────── runner ───────────────────────────
##
## A day is an app whose `main!` just calls `run!`:
##
##     main! = \args ->
##         run!({ day: 1, part1: part1, part2: part2 }, args)
##
##         Ok({})
##
## Parts are pure `Str -> Result Str Str` (errors are printed as the message);
## the runner handles the input flags, prints answers in colour and times
## each part. Keep the runner's types concrete: this roc nightly's
## monomorphizer chokes (panics or hangs) on open error unions threaded
## through bang-defs.

Opts : { path : Str, only : [Both, One, Two] }

Parsed : [Opts Opts, Usage]

Path : [Default, Example Str, File Str]

run! : { day : I64, part1 : Str -> Result Str Str, part2 : Str -> Result Str Str }, List Arg => {}
run! = \spec, rawArgs ->
    args = List.map(rawArgs, display)

    when parse_args(List.drop_at(args, 0), spec.day) is
        Usage -> usage!(spec.day)
        Opts(opts) -> run_opts!(spec, opts)

run_opts! : { day : I64, part1 : Str -> Result Str Str, part2 : Str -> Result Str Str }, Opts => {}
run_opts! = \spec, opts ->
    when read_utf8!(opts.path) is
        Ok(text) -> with_input!(spec, opts, text)
        Err(_) -> missing!(opts.path, spec.day)

with_input! : { day : I64, part1 : Str -> Result Str Str, part2 : Str -> Result Str Str }, Opts, Str => {}
with_input! = \spec, opts, text ->
    _ = line!("\u(001b)[33m--- Day $(Num.to_str(spec.day)) ---\u(001b)[0m\u(001b)[2m  $(opts.path)\u(001b)[0m")

    when opts.only is
        Both -> both_parts!(spec, text)
        One -> run_part!(1, spec.part1, text)
        Two -> run_part!(2, spec.part2, text)

both_parts! : { day : I64, part1 : Str -> Result Str Str, part2 : Str -> Result Str Str }, Str => {}
both_parts! = \spec, text ->
    run_part!(1, spec.part1, text)
    run_part!(2, spec.part2, text)

run_part! : I64, (Str -> Result Str Str), Str => {}
run_part! = \n, part, input ->
    before = now!({})
    outcome = part(input)
    after = now!({})
    ns = to_nanos_since_epoch(after) - to_nanos_since_epoch(before)

    msg = when outcome is
        Ok(ans) ->
            "\u(001b)[1mPart $(Num.to_str(n)): \u(001b)[0m\u(001b)[32m$(ans)\u(001b)[0m\u(001b)[2m  ($(fmt_time(ns)))\u(001b)[0m"
        Err(e) ->
            "\u(001b)[1mPart $(Num.to_str(n)): \u(001b)[0m\u(001b)[31merror: $(e)\u(001b)[0m"

    _ = line!(msg)

    {}

missing! : Str, I64 => {}
missing! = \path, day ->
    _ = line!("\u(001b)[31mmissing input file: $(path)\u(001b)[0m")

    hint = if Str.contains(path, "example") then
        "paste the example from the puzzle into that file"
    else
        "fetch it with: just get $(Num.to_str(day))"

    _ = line!(hint)

    {}

usage! : I64 => {}
usage! = \day ->
    _ = line!("usage: just day $(Num.to_str(day)) [-p 1|2] [-e [N]] [-i FILE]")
    _ = line!("  -p, --part N       run only part N")
    _ = line!("  -e, --example [N]  use input/day$(zpad(day)).example[N].txt")
    _ = line!("  -i, --input FILE   use FILE as input")

    {}

parse_args : List Str, I64 -> Parsed
parse_args = \args, day ->
    parse_help(args, day, Both, Default)

parse_help : List Str, I64, [Both, One, Two], Path -> Parsed
parse_help = \args, day, only, path ->
    when args is
        [] ->
            Opts({ path: default_path(day, path), only: only })
        [head, .. as rest] ->
            when head is
                "-p" ->
                    when rest is
                        [n, .. as rest2] -> parse_help(rest2, day, only_from(n), path)
                        [] -> Usage
                "--part" ->
                    when rest is
                        [n, .. as rest2] -> parse_help(rest2, day, only_from(n), path)
                        [] -> Usage
                "-e" -> parse_example(rest, day, only)
                "--example" -> parse_example(rest, day, only)
                "-i" ->
                    when rest is
                        [f, .. as rest2] -> parse_help(rest2, day, only, File(f))
                        [] -> Usage
                "--input" ->
                    when rest is
                        [f, .. as rest2] -> parse_help(rest2, day, only, File(f))
                        [] -> Usage
                "-h" -> Usage
                "--help" -> Usage
                _ -> Usage

parse_example : List Str, I64, [Both, One, Two] -> Parsed
parse_example = \args, day, only ->
    when args is
        [head, .. as rest] ->
            when Str.to_u64(head) is
                Ok(m) -> parse_help(rest, day, only, Example(Num.to_str(m)))
                Err(_) -> parse_help(args, day, only, Example(""))
        [] -> parse_help(args, day, only, Example(""))

only_from : Str -> [Both, One, Two]
only_from = \n ->
    when Str.to_u64(n) is
        Ok(1) -> One
        Ok(2) -> Two
        _ -> Both

default_path : I64, Path -> Str
default_path = \day, path ->
    base = "input/day$(zpad(day))"
    when path is
        Default -> "$(base).txt"
        Example(suffix) -> "$(base).example$(suffix).txt"
        File(f) -> f

## ─────────────────────────── input helpers ───────────────────────────

## Split on newlines, dropping any trailing blank line.
lines : Str -> List Str
lines = \text -> Str.split_on(Str.trim_end(text), "\n")

## Split on blank lines, dropping any trailing blank block.
blocks : Str -> List Str
blocks = \text -> Str.split_on(Str.trim_end(text), "\n\n")

## Split on spaces, dropping empty pieces.
words : Str -> List Str
words = \text ->
    List.keep_if(Str.split_on(text, " "), \w -> !(Str.is_empty(w)))

## Every integer in the text (signed), e.g. "a-12, 34" => [-12, 34].
ints : Str -> List I64
ints = \text ->
    state = List.walk(
        Str.to_utf8(text),
        { out: [], cur: [], neg: Bool.false },
        \{ out, cur, neg }, byte ->
            if byte >= 48 && byte <= 57 then
                { out: out, cur: List.append(cur, byte), neg: neg }
            else if byte == 45 then
                # '-' starts a negative number only when no digits are in progress
                when cur is
                    [] -> { out: out, cur: [], neg: Bool.true }
                    _ -> { out: flush(out, cur, neg), cur: [], neg: Bool.false }
            else
                when cur is
                    [] -> { out: out, cur: [], neg: Bool.false }
                    _ -> { out: flush(out, cur, neg), cur: [], neg: Bool.false }
    )

    flush(state.out, state.cur, state.neg)

flush : List I64, List U8, Bool -> List I64
flush = \out, digits, neg ->
    when digits is
        [] -> out
        _ ->
            n = List.walk(digits, 0, \acc, d -> acc * 10 + Num.to_i64(d - 48))
            List.append(out, if neg then 0 - n else n)

## `ints` of each line.
line_ints : Str -> List (List I64)
line_ints = \text -> List.map(lines(text), ints)

## ─────────────────────────── points & grids ───────────────────────────

Point : { x : I64, y : I64 }

p : I64, I64 -> Point
p = \x, y -> { x: x, y: y }

add : Point, Point -> Point
add = \a, b -> { x: a.x + b.x, y: a.y + b.y }

manhattan : Point, Point -> I64
manhattan = \a, b -> Num.abs(a.x - b.x) + Num.abs(a.y - b.y)

dirs4 : List Point
dirs4 = [p(0, -1), p(1, 0), p(0, 1), p(-1, 0)]

dirs8 : List Point
dirs8 = [
    p(0, -1),
    p(1, -1),
    p(1, 0),
    p(1, 1),
    p(0, 1),
    p(-1, 1),
    p(-1, 0),
    p(-1, -1),
]

neighbors4 : Point -> List Point
neighbors4 = \pt -> List.map(dirs4, \d -> add(pt, d))

neighbors8 : Point -> List Point
neighbors8 = \pt -> List.map(dirs8, \d -> add(pt, d))

## A grid of bytes; `w`/`h` count columns/rows (assumed rectangular).
Grid : { w : I64, h : I64, rows : List (List U8) }

grid : Str -> Grid
grid = \text ->
    rows = List.map(lines(text), Str.to_utf8)
    { w: row_width(rows), h: List.len(rows) |> Num.to_i64, rows: rows }

row_width : List (List U8) -> I64
row_width = \rows ->
    when List.first(rows) is
        Ok(r) -> List.len(r) |> Num.to_i64
        Err(_) -> 0

grid_get : Grid, Point -> Result U8 [OutOfBounds]
grid_get = \g, pt ->
    when List.get(g.rows, Num.to_u64(pt.y)) is
        Ok(row) -> List.get(row, Num.to_u64(pt.x))
        Err(_) -> Err(OutOfBounds)

in_bounds : Grid, Point -> Bool
in_bounds = \g, pt -> pt.x >= 0 && pt.x < g.w && pt.y >= 0 && pt.y < g.h

grid_find_all : Grid, U8 -> List Point
grid_find_all = \g, needle ->
    List.walk_with_index(
        g.rows,
        [],
        \acc, row, y ->
            List.walk_with_index(
                row,
                acc,
                \acc2, b, x ->
                    if b == needle then
                        List.append(acc2, p(Num.to_i64(x), Num.to_i64(y)))
                    else
                        acc2
            ),
    )

## ─────────────────────────── misc ───────────────────────────

zpad : I64 -> Str
zpad = \n ->
    if n < 10 then
        "0$(Num.to_str(n))"
    else
        Num.to_str(n)

fmt_time : I128 -> Str
fmt_time = \ns ->
    if ns < 1_000 then
        "$(Num.to_str(ns)) ns"
    else if ns < 1_000_000 then
        two_dec(ns, 1_000, " µs")
    else if ns < 1_000_000_000 then
        two_dec(ns, 1_000_000, " ms")
    else
        two_dec(ns, 1_000_000_000, " s")

two_dec : I128, I128, Str -> Str
two_dec = \ns, unit, suffix ->
    hundredths = Num.div_trunc(ns * 100, unit)
    frac = Num.rem(hundredths, 100)
    frac_str = if frac < 10 then "0$(Num.to_str(frac))" else Num.to_str(frac)
    "$(Num.to_str(Num.div_trunc(hundredths, 100))).$(frac_str)$(suffix)"


