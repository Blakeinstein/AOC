#!/usr/bin/env bash
# Shared AOC helpers: pull a day's input and extract its example input(s).
#
# Works for any year directory: run it with -C pointing at the year root (or
# from inside it). Real input comes from the rust `aoc` CLI (session cookie in
# ~/.adventofcode.session); the example is extracted from the puzzle markdown
# (also via `aoc`) by piping it through `aichat`, stripping any ``` fences the
# model leaves around the answer.
#
# usage: aoc-fetch.sh [-C YEAR_DIR] YEAR DAY [EXAMPLE_N]
#   YEAR_DIR  defaults to the current directory; inputs land in YEAR_DIR/input
#   EXAMPLE_N optional; with it only extracts example number N (counting
#             distinct example inputs in order of appearance, including any
#             new example introduced in Part Two)
#
# examples:
#   aoc-fetch.sh 2017 1            # input/day01.txt + input/day01.example.txt
#   aoc-fetch.sh 2017 5 2          # only input/day05.example2.txt
set -euo pipefail

dir="."
if [[ "${1:-}" == "-C" ]]; then dir="$2"; shift 2; fi
cd "$dir"

year="${1:?usage: aoc-fetch.sh [-C YEAR_DIR] YEAR DAY [EXAMPLE_N]}"
day="${2:?missing day}"
n="${3:-}"

[[ "$year" =~ ^[0-9]+$ && "$day" =~ ^[0-9]+$ ]] || { echo "error: expected numbers, got '$year $day'" >&2; exit 2; }
dd=$(printf "%02d" "$((10#$day))")
mkdir -p input

# Always pin the session file: a stale ADVENT_OF_CODE_SESSION env var would
# otherwise take precedence inside aoc-cli and break authenticated requests.
session=("${AOC_SESSION_FILE:-$HOME/.adventofcode.session}")

fetch_input() {
    local out="input/day$dd.txt"
    if [[ -s "$out" ]]; then
        echo "$out already present ($(wc -l < "$out") lines)"
        return 0
    fi
    if aoc download -y "$year" -d "$day" -q -s "${session[0]}" -I -i "$out" 2>/dev/null; then
        echo "fetched $out ($(wc -l < "$out") lines)"
    else
        echo "could not fetch $out (run manually: aoc download -y $year -d $day -s ${session[0]} -I -i $out)" >&2
        return 1
    fi
}

fetch_example() {
    command -v aichat >/dev/null || { echo "error: aichat is not installed" >&2; return 1; }
    local out="input/day$dd.example$n.txt"
    local tmp
    tmp=$(mktemp)
    trap 'rm -f "$tmp"' RETURN

    aoc download -y "$year" -d "$day" -q -s "${session[0]}" -o -P -p "$tmp" \
        || { echo "could not download the puzzle markdown" >&2; return 1; }

    local which="the first example puzzle input"
    [[ -n "$n" ]] && which="example puzzle input number $n (counting distinct example inputs in order of appearance, including any new example introduced in Part Two)"
    local prompt="The text piped in is the Markdown of an Advent of Code puzzle. Reply with $which exactly as it appears in the puzzle: if it is a fenced code block keep every line and its whitespace, if it is an inline code span reply with just its contents. Reply with only that input; no explanation, no markdown, no code fences."
    local model=()
    [[ -n "${AOC_AICHAT_MODEL:-}" ]] && model=(-m "$AOC_AICHAT_MODEL")

    # strip ``` fences the model sometimes wraps its reply in
    aichat -S "${model[@]}" "$prompt" < "$tmp" | sed -e '/^```/d' > "$out"
    echo "wrote $out ($(wc -l < "$out") lines):"
    head -n 8 "$out"
    echo "(check it against the puzzle - an LLM can get it wrong)"
}

if [[ -n "$n" ]]; then
    fetch_example
else
    fetch_input
    fetch_example || echo "(no example extracted - paste it into input/day$dd.example.txt)"
fi
