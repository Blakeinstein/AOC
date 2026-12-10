#!/usr/bin/env bash
set -euo pipefail
cd "$(dirname "$0")/.."

YEAR=2026

pad() {
    [[ "${1:-}" =~ ^[0-9]+$ ]] || { echo "error: expected a day number, got '${1:-}'" >&2; exit 2; }
    printf "%02d" "$((10#$1))"
}

cmd="${1:-help}"; shift || true
case "$cmd" in
new)
    dd=$(pad "${1:-}"); day=$((10#$dd)); file="days/day$dd.mojo"
    if [[ -e "$file" ]]; then echo "$file already exists" >&2; exit 1; fi
    mkdir -p days input
    sed -e "s/{{DAY}}/$day/g" -e "s/{{YEAR}}/$YEAR/g" templates/day.mojo > "$file"
    touch "input/day$dd.example.txt"
    echo "created $file and input/day$dd.example.txt"
    [[ -x build/aocli ]] || pixi run build-cli >/dev/null
    build/aocli get -y "$YEAR" -d "$day" -o "input/day$dd.txt" \
        || echo "(could not fetch input - run: pixi run cli get -d $day)"
    if command -v aichat >/dev/null; then
        "$0" example "$day" || echo "(could not extract the example - run: pixi run example $day)"
    else
        echo "aichat not found; paste the example into input/day$dd.example.txt"
    fi
    ;;
run)
    dd=$(pad "${1:-}"); shift
    exec mojo run -debug-level=line-tables -I . "days/day$dd.mojo" "$@"
    ;;
build)
    dd=$(pad "${1:-}"); mkdir -p build
    mojo build -debug-level=line-tables -I . "days/day$dd.mojo" -o "build/day$dd"
    echo "built build/day$dd (run it from $(pwd))"
    ;;
example)
    dd=$(pad "${1:-}"); day=$((10#$dd)); n="${2:-}"
    command -v aichat >/dev/null || { echo "error: aichat is not installed" >&2; exit 1; }
    [[ -x build/aocli ]] || pixi run build-cli >/dev/null
    out="input/day$dd.example$n.txt"
    which="the first example puzzle input"
    [[ -n "$n" ]] && which="example puzzle input number $n (counting distinct example inputs in order of appearance, including any new example introduced in Part Two)"
    prompt="The text piped in is the HTML of an Advent of Code puzzle. Reply with $which exactly as it appears inside its <pre><code> block: decode HTML entities, drop tags such as <em>, keep every line and its whitespace. Reply with only that input; no explanation, no markdown, no code fences."
    html=$(build/aocli view -y "$YEAR" -d "$day" --raw)
    model=()
    [[ -n "${AOC_AICHAT_MODEL:-}" ]] && model=(-m "$AOC_AICHAT_MODEL")
    reply=$(printf '%s\n' "$html" | aichat -S "${model[@]}" "$prompt")
    printf '%s\n' "$reply" | sed -e '/^```/d' > "$out"
    echo "wrote $out ($(wc -l < "$out") lines):"
    head -n 8 "$out"
    ;;
util)
    name="${1:-}"
    [[ "$name" =~ ^[a-z_][a-z0-9_]*$ ]] || { echo "error: util name must be a lowercase identifier, got '$name'" >&2; exit 2; }
    file="aoc/$name.mojo"
    if [[ -e "$file" ]]; then echo "$file already exists" >&2; exit 1; fi
    printf 'def %s_placeholder() -> Int:\n    return 0\n' "$name" > "$file"
    printf 'from .%s import %s_placeholder\n' "$name" "$name" >> aoc/__init__.mojo
    echo "created $file (exported as ${name}_placeholder from the aoc package)"
    ;;
all)
    shopt -s nullglob
    for f in days/day*.mojo; do mojo run -I . "$f" "$@"; echo; done
    ;;
*)
    echo "usage: aoc.sh new <day> | run <day> [-p N] [-e [N]] [-i FILE] | build <day> | example <day> [N] | util <name> | all"
    ;;
esac
