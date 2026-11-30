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
    if [[ -x build/aocli ]]; then
        build/aocli get -y "$YEAR" -d "$day" -o "input/day$dd.txt" \
            || echo "(could not fetch input yet - run: pixi run cli get -d $day)"
    else
        echo "fetch input with: pixi run cli get -d $day"
    fi
    ;;
run)
    dd=$(pad "${1:-}"); shift
    exec mojo run -I . "days/day$dd.mojo" "$@"
    ;;
build)
    dd=$(pad "${1:-}"); mkdir -p build
    mojo build -I . "days/day$dd.mojo" -o "build/day$dd"
    echo "built build/day$dd (run it from $(pwd))"
    ;;
util)
    name="${1:-}"
    [[ "$name" =~ ^[a-z_][a-z0-9_]*$ ]] || { echo "error: util name must be a lowercase identifier, got '$name'" >&2; exit 2; }
    file="aoc/$name.mojo"
    if [[ -e "$file" ]]; then echo "$file already exists" >&2; exit 1; fi
    printf 'def %s_placeholder() -> Int:\n    return 0\n' "$name" > "$file"
    echo "from .$name import *" >> aoc/__init__.mojo
    echo "created $file (exported via 'from aoc import *')"
    ;;
all)
    shopt -s nullglob
    for f in days/day*.mojo; do mojo run -I . "$f" "$@"; echo; done
    ;;
*)
    echo "usage: aoc.sh new <day> | run <day> [-p N] [-e [N]] [-i FILE] | build <day> | util <name> | all"
    ;;
esac
