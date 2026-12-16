#!/usr/bin/env bash
set -euo pipefail
cd "$(dirname "$0")/.."

YEAR=2017
# shared input/example fetcher at the repo root
FETCH=../scripts/aoc-fetch.sh

pad() {
    [[ "${1:-}" =~ ^[0-9]+$ ]] || { echo "error: expected a day number, got '${1:-}'" >&2; exit 2; }
    printf "%02d" "$((10#$1))"
}

cmd="${1:-help}"; shift || true
case "$cmd" in
new)
    dd=$(pad "${1:-}"); day=$((10#$dd)); file="days/day$dd.roc"
    if [[ -e "$file" ]]; then echo "$file already exists" >&2; exit 1; fi
    mkdir -p days input
    # Roc resolves module imports flat, next to the app file: link the shared
    # aoc module into days/ (aoc/Aoc.roc stays the single source of truth).
    [[ -e days/Aoc.roc ]] || ln -s ../aoc/Aoc.roc days/Aoc.roc
    sed -e "s/{{DAY}}/$day/g" templates/day.roc > "$file"
    touch "input/day$dd.example.txt"
    echo "created $file and input/day$dd.example.txt"
    bash "$FETCH" -C . "$YEAR" "$day" \
        || echo "(could not fetch input/example - run: bash $FETCH $YEAR $day)"
    ;;
run)
    dd=$(pad "${1:-}"); shift
    mkdir -p build
    # compile into build/ (not next to the source) and run from there
    roc build "days/day$dd.roc" --output "build/day$dd"
    exec "build/day$dd" "$@"
    ;;
build)
    dd=$(pad "${1:-}"); mkdir -p build
    roc build --optimize "days/day$dd.roc" --output "build/day$dd"
    echo "built build/day$dd (run it from $(pwd))"
    ;;
get)
    dd=$(pad "${1:-}")
    exec bash "$FETCH" -C . "$YEAR" "$((10#$dd))"
    ;;
example)
    dd=$(pad "${1:-}"); day=$((10#$dd)); n="${2:-}"
    exec bash "$FETCH" -C . "$YEAR" "$day" "${n:+$n}"
    ;;
view)
    day=$((10#$(pad "${1:-}")))
    exec aoc read -y "$YEAR" -d "$day" -s "${AOC_SESSION_FILE:-$HOME/.adventofcode.session}"
    ;;
submit)
    dd=$(pad "${1:-}"); day=$((10#$dd)); part="${2:-}"; ans="${3:-}"
    [[ "$part" == 1 || "$part" == 2 ]] || { echo "usage: aoc.sh submit DAY PART ANSWER" >&2; exit 2; }
    exec aoc submit -y "$YEAR" -d "$day" -s "${AOC_SESSION_FILE:-$HOME/.adventofcode.session}" "$part" "$ans"
    ;;
util)
    name="${1:-}"
    [[ "$name" =~ ^[a-z][a-z0-9_]*$ ]] || { echo "error: util name must be a lowercase identifier, got '$name'" >&2; exit 2; }
    grep -q "^$name " aoc/Aoc.roc && { echo "aoc/Aoc.roc already defines $name" >&2; exit 1; }
    # expose it from the module header (insert right after `module [`) ...
    sed -i "0,/^module \[/s/^module \[/module [$name, /" aoc/Aoc.roc
    # ... and append a placeholder implementation
    cat >> aoc/Aoc.roc <<EOF

# TODO: replace this placeholder
$name : Str -> Str
$name = \input ->
    input
EOF
    echo "added $name to aoc/Aoc.roc (exported from the module header)"
    ;;
all)
    shopt -s nullglob
    mkdir -p build
    for f in days/day*.roc; do
        dd="${f#days/day}"; dd="${dd%.roc}"
        roc build "$f" --output "build/day$dd"
        "build/day$dd"; echo
    done
    ;;
*)
    echo "usage: aoc.sh new <day> | run <day> [-p N] [-e [N]] [-i FILE] | build <day> |"
    echo "       get <day> | example <day> [N] | view <day> | submit <day> <1|2> <answer> |"
    echo "       util <name> | all"
    ;;
esac
