from std.os.path import exists
from std.sys import argv
from std.time import perf_counter_ns

from .input import Input

comptime PartFn = def(Input) raises thin -> String

comptime _RESET = "\x1b[0m"
comptime _DIM = "\x1b[2m"
comptime _BOLD = "\x1b[1m"
comptime _GREEN = "\x1b[32m"
comptime _YELLOW = "\x1b[33m"
comptime _RED = "\x1b[31m"


def zpad(n: Int, width: Int) -> String:
    var s = String(n)
    while s.byte_length() < width:
        var padded = "0" + s
        s = padded^
    return s^


def _usage(day: Int):
    print(
        "usage: pixi run day",
        day,
        "[-p 1|2] [-e [N]] [-i FILE]\n"
        "  -p, --part N      run only part N\n"
        "  -e, --example [N] use input/dayDD.example[N].txt\n"
        "  -i, --input FILE  use FILE as input",
    )


def _fmt_time(ns: Int) -> String:
    if ns < 1_000:
        return String(ns, " ns")
    var unit = 1_000
    var name = " µs"
    if ns >= 1_000_000_000:
        unit, name = 1_000_000_000, " s"
    elif ns >= 1_000_000:
        unit, name = 1_000_000, " ms"
    var hundredths = ns * 100 // unit
    return String(hundredths // 100, ".", zpad(hundredths % 100, 2), name)


def _run_part(n: Int, f: PartFn, input: Input):
    var t0 = perf_counter_ns()
    try:
        var ans = f(input)
        var dt = perf_counter_ns() - t0
        print(
            _BOLD, "Part ", n, ": ", _RESET, _GREEN, ans, _RESET,
            _DIM, "  (", _fmt_time(dt), ")", _RESET,
            sep="",
        )
    except e:
        print(_BOLD, "Part ", n, ": ", _RESET, _RED, "error: ", e, _RESET, sep="")


def run(part1: PartFn, part2: PartFn, day: Int) raises:
    var args = argv()
    var parts = 3
    var path = String("input/day", zpad(day, 2), ".txt")
    var i = 1
    while i < len(args):
        var a = String(args[i])
        if a == "-p" or a == "--part":
            i += 1
            parts = 1 << (Int(args[i]) - 1)
        elif a == "-e" or a == "--example":
            var suffix = String()
            if i + 1 < len(args) and String(args[i + 1]).is_ascii_digit():
                i += 1
                suffix = String(args[i])
            path = String("input/day", zpad(day, 2), ".example", suffix, ".txt")
        elif a == "-i" or a == "--input":
            i += 1
            path = String(args[i])
        elif a == "-h" or a == "--help":
            _usage(day)
            return
        else:
            print("unknown argument:", a)
            _usage(day)
            return
        i += 1

    if not exists(path):
        print(_RED, "missing input file: ", path, _RESET, sep="")
        if "example" in path:
            print("paste the example from the puzzle page into that file")
        else:
            print("fetch it with: pixi run cli get -d", day)
        return

    var input = Input.from_file(path)
    print(_YELLOW, "--- Day ", day, " ---", _RESET, _DIM, "  ", path, _RESET, sep="")
    if parts & 1:
        _run_part(1, part1, input)
    if parts & 2:
        _run_part(2, part2, input)
