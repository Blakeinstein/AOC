from std.os import makedirs
from std.os.path import exists
from std.pathlib import Path
from std.python import Python, PythonObject
from std.sys import argv

from client import Cache, load_token, request, urlencode, now, est_date, VERSION
from html import (
    tokenize,
    text_of,
    known_answers,
    puzzle_title,
    render_puzzle,
    parse_events,
)
from term import (
    info,
    warn,
    fatal,
    page,
    terminal_width,
    wrap_pieces,
    Piece,
    RESET,
    BOLD,
    DIM,
    RED,
    GREEN,
    YELLOW,
    CYAN,
    GOLD,
    SILVER,
)

comptime HELP = """\x1b[1;93maocli\x1b[0m - Advent of Code from your terminal (Mojo port of aocgo's aocli)

\x1b[1mUSAGE\x1b[0m  aocli <command> [-y YEAR] [-d DAY] [options]

\x1b[1mCOMMANDS\x1b[0m
  get                  Download your puzzle input       [-o FILE] (default input/dayDD.txt or input.txt)
  view                 Show the puzzle text             [--no-pager] [--raw] [-f saved_page.html]
  submit <answer>      Submit an answer                 [-p 1|2] (part is auto-detected)
  reload               Re-download page + input, ignoring the cache
  user                 Stars per year for your account  [--clear wipes the local cache]
  leaderboard          Private leaderboard              [-l ID] (or $AOC_LEADERBOARD_ID)
  new                  Copy a template for a new day    [-b templates/day.mojo] [-o days/dayDD.mojo]
  health               Check the session token works
  version              Print the version
  help                 This text

\x1b[1mDATE SELECTION\x1b[0m
  -y/--year and -d/--day (2-digit years like 16 work). If omitted they are taken
  from the current path (.../2026/..., .../2026/7/, .../day07...), then from today's date
  in December.

\x1b[1mSETUP\x1b[0m
  Session cookie in ~/.config/aocgo/session.token or $AOC_SESSION_TOKEN (shared with
  the Go aocli). Set $AOC_USER_AGENT to identify yourself to AoC (e.g. include an email).
  Cache: ~/.cache/aocli-mojo/"""


struct Opts(Movable):
    var cmd: String
    var positional: List[String]
    var year: String
    var day: String
    var part: Int
    var out: String
    var base: String
    var board: String
    var file: String
    var pager: Bool
    var raw: Bool
    var clear: Bool

    def __init__(out self):
        self.cmd = ""
        self.positional = List[String]()
        self.year = ""
        self.day = ""
        self.part = 0
        self.out = ""
        self.base = ""
        self.board = ""
        self.file = ""
        self.pager = True
        self.raw = False
        self.clear = False


def _value(args: List[String], flag: String, i: Int) raises -> String:
    if i >= len(args):
        raise Error(flag + " needs a value")
    return String(args[i])


def parse_args() raises -> Opts:
    var o = Opts()
    var args = List[String]()
    for a in argv():
        args.append(String(a))
    var i = 1


    while i < len(args):
        var a = String(args[i])
        if a == "-y" or a == "--year":
            i += 1
            o.year = _value(args, a, i)
        elif a == "-d" or a == "--day":
            i += 1
            o.day = _value(args, a, i)
        elif a == "-p" or a == "--part":
            i += 1
            o.part = Int(_value(args, a, i))
        elif a == "-o" or a == "--out":
            i += 1
            o.out = _value(args, a, i)
        elif a == "-b" or a == "--base":
            i += 1
            o.base = _value(args, a, i)
        elif a == "-l" or a == "--leaderboard":
            i += 1
            o.board = _value(args, a, i)
        elif a == "-f" or a == "--file":
            i += 1
            o.file = _value(args, a, i)
        elif a == "--raw":
            o.raw = True
        elif a == "--no-pager":
            o.pager = False
        elif a == "--clear":
            o.clear = True
        elif a == "-h" or a == "--help":
            o.cmd = "help"
        elif a.startswith("-") and a.byte_length() > 1 and not a[byte=1:].is_ascii_digit():
            raise Error("unknown option " + a)
        elif not o.cmd:
            o.cmd = a
        else:
            o.positional.append(a)
        i += 1
    if not o.cmd:
        o.cmd = "help"
    return o^


def parse_year(s: String) raises -> Int:
    var y = Int(s)
    if y < 100:
        y += 2000
    var latest = est_date()[0]
    if y < 2015 or y > latest:
        raise Error(String("year must be between 2015 and ", latest, ", got ", s))
    return y


def parse_day(s: String) raises -> Int:
    var d = Int(s)
    if d < 1 or d > 25:
        raise Error("day must be between 1 and 25, got " + s)
    return d


def _digits_after(s: String, prefix: String) -> Int:
    if not s.startswith(prefix):
        return -1
    var rest = String(s[byte = prefix.byte_length() :])
    var end = 0
    var b = rest.as_bytes()
    while end < len(b) and b[end] >= UInt8(ord("0")) and b[end] <= UInt8(ord("9")):
        end += 1
    if end == 0:
        return -1
    try:
        return Int(rest[byte=:end])
    except:
        return -1


def resolve(o: Opts, need_day: Bool) raises -> Tuple[Int, Int]:
    var year = 0
    var day = 0
    if o.year:
        year = parse_year(o.year)
    if o.day:
        day = parse_day(o.day)

    if year == 0 or day == 0:
        var cwd = String(py=Python.import_module("os").getcwd())
        var comps = cwd.split("/")
        var cy = 0
        var cd = 0
        for k in range(len(comps)):
            var c = String(comps[k])
            var y = _digits_after(c, "")
            if y >= 2015 and y <= 2099 and c.byte_length() == 4:
                cy = y
                cd = 0
            elif cy > 0:
                var dv = _digits_after(c, "day")
                if dv < 0 and c.is_ascii_digit():
                    dv = _digits_after(c, "")
                if dv >= 1 and dv <= 25:
                    cd = dv
        if year == 0:
            year = cy
        if day == 0 and (cy == year or cy == 0):
            day = cd

    var today = est_date()
    if year == 0:
        year = today[0] if today[1] == 12 else today[0] - 1
    if day == 0 and need_day:
        if today[0] == year and today[1] == 12 and today[2] <= 25:
            day = today[2]
        else:
            raise Error("couldn't work out the day; pass -d DAY")
    return (year, day)


def _http_error(status: Int, what: String) -> Error:
    if status == 400 or status == 500:
        return Error(
            String(what, " request failed (HTTP ", status, "): the session token was"
            " rejected; log in again and copy a fresh `session` cookie")
        )
    return Error(String(what, " request failed: HTTP ", status))


def fetch_page(cache: Cache, token: String, year: Int, day: Int, force: Bool = False) raises -> String:
    if not force:
        var cached = cache.read(year, day, "page.html")
        if cached:
            return cached.value()
    var r = request("GET", String("/", year, "/day/", day), token)
    if r.status == 404:
        raise Error(String("day ", day, " of ", year, " isn't unlocked yet"))
    if r.status != 200:
        raise _http_error(r.status, "puzzle page")
    cache.write(year, day, "page.html", r.body)
    return r.body


def fetch_input(cache: Cache, token: String, year: Int, day: Int, force: Bool = False) raises -> String:
    if not force:
        var cached = cache.read(year, day, "input.txt")
        if cached:
            return cached.value()
    var r = request("GET", String("/", year, "/day/", day, "/input"), token)
    if "Please log in" in r.body:
        raise _http_error(400, "input")
    if r.status == 404:
        raise Error(String("day ", day, " of ", year, " isn't unlocked yet"))
    if r.status != 200:
        raise _http_error(r.status, "input")
    cache.write(year, day, "input.txt", r.body)
    return r.body


def cmd_get(o: Opts) raises:
    var tok = load_token()[0]
    var yd = resolve(o, True)
    var data = fetch_input(Cache(tok), tok, yd[0], yd[1])
    var out = o.out
    if not out:
        out = String("input/day", "0" if yd[1] < 10 else "", yd[1], ".txt") if exists("input") else String(
            "input.txt"
        )
    Path(out).write_text(data)
    info("Input for ", String(yd[0]), " day ", String(yd[1]), " saved to ", out)


def cmd_view(o: Opts, force: Bool = False) raises:
    if o.file:
        page(render_puzzle(Path(o.file).read_text(), terminal_width()), o.pager)
        return
    var tok = load_token()[0]
    var yd = resolve(o, True)
    var html = fetch_page(Cache(tok), tok, yd[0], yd[1], force)
    if o.raw:
        var start = html.find("<article")
        var end = html.rfind("</article>")
        if start is None or end is None:
            raise Error("no puzzle text found on the page")
        print(html[byte = start[] : end[] + 10])
        return
    var body = render_puzzle(html, terminal_width())
    var url = String("https://adventofcode.com/", yd[0], "/day/", yd[1])
    page(body + DIM + url + RESET, o.pager)


def cmd_reload(o: Opts) raises:
    var tok = load_token()[0]
    var yd = resolve(o, True)
    var cache = Cache(tok)
    var html = fetch_page(cache, tok, yd[0], yd[1], True)
    _ = fetch_input(cache, tok, yd[0], yd[1], True)
    info("Reloaded ", puzzle_title(html), " (", String(len(known_answers(html))), "/2 stars)")


def _parse_wait(msg: String) raises -> Int:
    var i = msg.find("You have ")
    if i is not None and "left to wait" in msg:
        var secs = 0
        var num = 0
        for c in msg[byte = i[] + 9 :].as_bytes():
            if c >= UInt8(ord("0")) and c <= UInt8(ord("9")):
                num = num * 10 + Int(c - UInt8(ord("0")))
            elif c == UInt8(ord("m")):
                secs += num * 60
                num = 0
            elif c == UInt8(ord("s")):
                secs += num
                num = 0
            elif c == UInt8(ord("l")):
                break
        return secs
    var w = msg.find("wait ")
    if w is not None:
        var rest = String(msg[byte = w[] + 5 :])
        if rest.startswith("one minute"):
            return 60
        var n = _digits_after(rest, "")
        if n > 0:
            return n * 60
    return 60


def _verdict_ok(state: PythonObject, part: Int, answer: String) raises -> String:
    var subs = state["submissions"][String(part)]
    var as_int = Optional[Int](None)
    try:
        as_int = Int(answer)
    except:
        pass
    for k in range(len(subs)):
        var prev = String(py=subs[k]["answer"])
        var result = String(py=subs[k]["result"])
        if prev == answer:
            return String("already submitted ", answer, " for part ", part, " (", result, ")")
        if as_int:
            try:
                var p = Int(prev)
                if result == "too high" and as_int.value() >= p:
                    return String(answer, " can't be right: ", prev, " was already too high")
                if result == "too low" and as_int.value() <= p:
                    return String(answer, " can't be right: ", prev, " was already too low")
            except:
                pass
    return ""


def cmd_submit(o: Opts) raises:
    if len(o.positional) != 1:
        raise Error("usage: aocli submit <answer> [-y YEAR -d DAY -p PART]")
    var answer = String(o.positional[0].strip())
    if not answer:
        raise Error("empty answer")
    var tok = load_token()[0]
    var yd = resolve(o, True)
    var year = yd[0]
    var day = yd[1]
    var cache = Cache(tok)
    var state = cache.load_state(year, day)

    var t = now()
    var lockout = Float64(py=state["lockout_until"])
    if t < lockout:
        warn("Still locked out for ", String(Int(lockout - t) + 1), "s; not submitting.")
        return

    var html = fetch_page(cache, tok, year, day)
    var answers = known_answers(html)
    for k in range(len(answers)):
        if answers[k] == answer:
            info("That's the correct answer for part ", String(k + 1), " (already solved; nothing sent).")
            return

    var part = o.part
    if part == 0:
        if len(answers) >= 2:
            info("Both parts are already solved.")
            return
        part = len(answers) + 1
    elif part != 1 and part != 2:
        raise Error("part must be 1 or 2")
    if part == 2 and len(answers) == 0:
        raise Error("part 1 isn't solved yet")

    var why_not = _verdict_ok(state, part, answer)
    if why_not:
        warn("Not submitted: ", why_not)
        return

    info("Submitting ", BOLD + answer + RESET, " for ", String(year), " day ", String(day), " part ", String(part), "...")
    var r = request(
        "POST", String("/", year, "/day/", day, "/answer"), tok, urlencode(part, answer)
    )
    if r.status != 200:
        raise Error(String("submit failed: HTTP ", r.status))
    var msg = String(text_of(tokenize(r.body), "article").strip())
    var short = msg
    var cut = short.find("[Return to")
    if cut is not None:
        var head = String(short[byte=:cut[]].strip())
        short = head^
    var cut2 = short.find(" If you're stuck")
    if cut2 is not None:
        var head2 = String(short[byte=:cut2[]].strip())
        short = head2^

    var result: String
    var color: String
    if "That's the right answer" in msg:
        result, color = "correct", GREEN
    elif "That's not the right answer" in msg:
        color = RED
        if "too high" in msg:
            result = "too high"
        elif "too low" in msg:
            result = "too low"
        else:
            result = "wrong"
        state["lockout_until"] = now() + Float64(_parse_wait(msg))
    elif "You gave an answer too recently" in msg:
        result, color = "rate-limited", YELLOW
        state["lockout_until"] = now() + Float64(_parse_wait(msg))
    elif "right level" in msg:
        result, color = "wrong level", YELLOW
    else:
        result, color = "unknown", YELLOW

    if result != "rate-limited" and result != "wrong level" and result != "unknown":
        var entry = Python.dict()
        entry["answer"] = answer
        entry["result"] = result
        entry["time"] = now()
        state["submissions"][String(part)].append(entry)
    cache.save_state(year, day, state)

    var pieces = List[Piece]()
    pieces.append(Piece(short, color))
    print(wrap_pieces(pieces, terminal_width()))
    if result == "correct" or result == "wrong level":
        var fresh = fetch_page(cache, tok, year, day, True)
        var n = len(known_answers(fresh))
        if result == "correct":
            info(String(n), "/2 stars for day ", String(day), ". Run `aocli view` for what's next.")


def cmd_user(o: Opts) raises:
    var tok = load_token()[0]
    var cache = Cache(tok)
    if o.clear:
        if exists(cache.root):
            Python.import_module("shutil").rmtree(cache.root)
        info("Cleared cache at ", cache.root)
        return
    var r = request("GET", "/events", tok)
    if r.status != 200:
        raise Error(String("events request failed: HTTP ", r.status))
    var parsed = parse_events(r.body)
    var name = parsed[0]
    ref years = parsed[1]
    if not name or "[Log In]" in name:
        raise Error("not logged in; check your session token")
    print(BOLD, name, RESET, sep="")
    var total = 0
    for ys in years:
        var max_stars = 24 if ys.year >= 2025 else 50
        var filled = ys.stars * 25 // max_stars
        var bar = GOLD + String("*") * filled + RESET + DIM + String("·") * (25 - filled) + RESET
        var count = String(ys.stars)
        print("  ", ys.year, "  ", bar, "  ", " " * (2 - count.byte_length()), count, "/", max_stars, sep="")
        total += ys.stars
    print(BOLD, "  total ", RESET, GOLD, total, "*", RESET, sep="")


def _hms(secs: Int) -> String:
    if secs < 0:
        return "--:--:--"
    if secs >= 100 * 3600:
        return ">100h"
    var h = secs // 3600
    var m = (secs // 60) % 60
    var s = secs % 60
    return String(
        "0" if h < 10 else "", h, ":", "0" if m < 10 else "", m, ":", "0" if s < 10 else "", s
    )


def _pad(s: String, w: Int, right: Bool = False) -> String:
    var n = 0
    for _ in s.codepoints():
        n += 1
    var fill = String(" ") * max(0, w - n)
    return fill + s if right else s + fill


def cmd_leaderboard(o: Opts) raises:
    var board = o.board
    if not board:
        board = String(Python.import_module("os").environ.get("AOC_LEADERBOARD_ID", ""))
    if not board:
        raise Error(
            "the global leaderboard is gone since 2025; pass a private board with -l ID"
            " (the number in its URL) or set $AOC_LEADERBOARD_ID"
        )
    var tok = load_token()[0]
    var yd = resolve(o, False)
    var year = yd[0]
    var day = yd[1] if o.day else 0
    var cache = Cache(tok)

    var dir = String(cache.root, "/", year)
    makedirs(dir, exist_ok=True)
    var path = String(dir, "/leaderboard-", board, ".json")
    var os = Python.import_module("os")
    var data: String
    if exists(path) and now() - Float64(py=os.path.getmtime(path)) < 900:
        data = Path(path).read_text()
    else:
        var r = request("GET", String("/", year, "/leaderboard/private/view/", board, ".json"), tok)
        if r.status != 200 or not r.body.startswith("{"):
            raise Error(String("couldn't load leaderboard ", board, " (HTTP ", r.status, "); is it yours / are you a member?"))
        data = r.body
        Path(path).write_text(data)

    var json = Python.import_module("json")
    var builtins = Python.import_module("builtins")
    var lb = json.loads(data)
    var members = builtins.list(lb["members"].values())
    var ndays = 12 if year >= 2025 else 25

    if day == 0:
        var key = Python.import_module("operator").itemgetter("local_score", "stars")
        var ranked = builtins.sorted(members, key=key, reverse=True)
        print(GOLD, "Private leaderboard ", board, " - ", year, RESET, sep="")
        var hdr = String("               ")
        for d in range(1, ndays + 1):
            hdr += String(d % 10)
        print(DIM, hdr, RESET, sep="")
        for k in range(len(ranked)):
            var m = ranked[k]
            var cdl = m["completion_day_level"]
            var row = String()
            for d in range(1, ndays + 1):
                var ds = String(d)
                if ds in cdl:
                    row += GOLD + "*" + RESET if "2" in cdl[ds] else SILVER + "*" + RESET
                else:
                    row += DIM + "·" + RESET
            var name = String(py=m["name"]) if m["name"] is not Python.none() else String(
                "(anonymous #", String(py=m["id"]), ")"
            )
            print(
                _pad(String(k + 1, ")"), 4, True), " ", _pad(String(py=m["local_score"]), 5, True),
                "  ", _pad(String(py=m["stars"]), 2, True), "*  ", row, "  ", name, sep="",
            )
        return

    var calendar = Python.import_module("calendar")
    var unlock = Int(py=calendar.timegm(Python.tuple(year, 12, day, 5, 0, 0)))
    print(GOLD, "Private leaderboard ", board, " - ", year, " day ", day, RESET, sep="")
    print(DIM, "          part 1    part 2", RESET, sep="")
    var rows = List[Tuple[Int, Int, String]]()
    for k in range(len(members)):
        var m = members[k]
        var cdl = m["completion_day_level"]
        var ds = String(day)
        if ds not in cdl:
            continue
        var lv = cdl[ds]
        var t1 = Int(py=lv["1"]["get_star_ts"]) - unlock if "1" in lv else -1
        var t2 = Int(py=lv["2"]["get_star_ts"]) - unlock if "2" in lv else -1
        var name = String(py=m["name"]) if m["name"] is not Python.none() else String(
            "(anonymous #", String(py=m["id"]), ")"
        )
        rows.append((t2, t1, name))
    for a in range(1, len(rows)):
        var b = a
        while b > 0 and _before(rows[b], rows[b - 1]):
            rows.swap_elements(b, b - 1)
            b -= 1
    for k in range(len(rows)):
        ref r = rows[k]
        print(
            _pad(String(k + 1, ")"), 4, True), "  ", SILVER, _hms(r[1]), RESET, "  ",
            GOLD, _hms(r[0]), RESET, "  ", r[2], sep="",
        )


def _before(a: Tuple[Int, Int, String], b: Tuple[Int, Int, String]) -> Bool:
    if (a[0] >= 0) != (b[0] >= 0):
        return a[0] >= 0
    if a[0] >= 0 and a[0] != b[0]:
        return a[0] < b[0]
    return a[1] < b[1]


def cmd_new(o: Opts) raises:
    var yd = resolve(o, True)
    var dd = String("0" if yd[1] < 10 else "", yd[1])
    var base = o.base if o.base else String("templates/day.mojo")
    var out = o.out if o.out else String("days/day", dd, ".mojo")
    if not exists(base):
        raise Error("base file " + base + " not found (use -b)")
    if exists(out):
        raise Error(out + " already exists")
    var text = Path(base).read_text().replace("{{DAY}}", String(yd[1])).replace("{{YEAR}}", String(yd[0]))
    var slash = out.rfind("/")
    if slash is not None and slash[] > 0:
        makedirs(out[byte=:slash[]], exist_ok=True)
    Path(out).write_text(text)
    info("Copied ", base, " to ", out)


def cmd_health() raises:
    var t = load_token()
    var tok = t[0]
    info("Found session token in ", t[1], " (", String(tok[byte=:6]), "…)")
    var r = request("GET", "/2015/day/1/input", tok)
    if r.status != 200:
        raise _http_error(r.status, "token check")
    var ev = request("GET", "/events", tok)
    var name = parse_events(ev.body)[0]
    info("Token works", String(", logged in as ") + BOLD + name + RESET if name else String(""), ". Happy solving!")


def main():
    try:
        var o = parse_args()
        if o.cmd == "help":
            print(HELP)
        elif o.cmd == "version":
            print("aocli (mojo) ", VERSION, sep="")
        elif o.cmd == "health":
            cmd_health()
        elif o.cmd == "get":
            cmd_get(o)
        elif o.cmd == "view":
            cmd_view(o)
        elif o.cmd == "reload":
            cmd_reload(o)
        elif o.cmd == "submit":
            cmd_submit(o)
        elif o.cmd == "user":
            cmd_user(o)
        elif o.cmd == "leaderboard" or o.cmd == "lb":
            cmd_leaderboard(o)
        elif o.cmd == "new":
            cmd_new(o)
        else:
            fatal("unknown command '" + o.cmd + "'; see `aocli help`")
    except e:
        fatal(String(e))
