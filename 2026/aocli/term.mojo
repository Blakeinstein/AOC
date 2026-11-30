from std.python import Python, PythonObject
from std.sys import exit

comptime RESET = "\x1b[0m"
comptime BOLD = "\x1b[1m"
comptime DIM = "\x1b[2m"
comptime RED = "\x1b[31m"
comptime GREEN = "\x1b[32m"
comptime YELLOW = "\x1b[33m"
comptime BLUE = "\x1b[34m"
comptime CYAN = "\x1b[36m"
comptime GOLD = "\x1b[1;93m"
comptime SILVER = "\x1b[37m"
comptime EM = "\x1b[1;97m"
comptime CODE_BG = "\x1b[48;5;236m"
comptime LINK = "\x1b[4;94m"


def info(*parts: String):
    var s = String()
    for p in parts:
        s += p
    print(CYAN, BOLD, "INFO ", RESET, s, sep="")


def warn(*parts: String):
    var s = String()
    for p in parts:
        s += p
    print(YELLOW, BOLD, "WARN ", RESET, s, sep="")


def fatal(msg: String):
    print(RED, BOLD, "ERRO ", RESET, msg, sep="")
    exit(1)


def visible_width(s: StringSlice) -> Int:
    var n = 0
    var in_esc = False
    for c in s.codepoints():
        var v = Int(c)
        if in_esc:
            if (v >= 0x41 and v <= 0x5A) or (v >= 0x61 and v <= 0x7A):
                in_esc = False
        elif v == 0x1B:
            in_esc = True
        else:
            n += 1
    return n


def terminal_width() -> Int:
    try:
        var shutil = Python.import_module("shutil")
        var cols = Int(py=shutil.get_terminal_size().columns)
        return max(40, min(cols - 4, 100))
    except:
        return 80


def stdout_is_tty() -> Bool:
    try:
        var os = Python.import_module("os")
        return Bool(py=os.isatty(1))
    except:
        return False


def page(text: String, use_pager: Bool) raises:
    if use_pager and stdout_is_tty():
        var shutil = Python.import_module("shutil")
        var rows = Int(py=shutil.get_terminal_size().lines)
        if text.count("\n") + 1 > rows and Bool(py=shutil.which("less")):
            var subprocess = Python.import_module("subprocess")
            var cmd = Python.list()
            cmd.append("less")
            cmd.append("-R")
            _ = subprocess.run(cmd, input=PythonObject(text).encode("utf-8"))
            return
    print(text)


@fieldwise_init
struct Piece(Copyable):
    var text: String
    var style: String


def wrap_pieces(pieces: List[Piece], width: Int, indent: String = "", hang: String = "") -> String:
    var words = List[List[Piece]]()
    var cur = List[Piece]()
    for p in pieces:
        var frag = String()
        for c in p.text.codepoints():
            if c == Codepoint.ord(" ") or c == Codepoint.ord("\n") or c == Codepoint.ord("\t"):
                if frag:
                    cur.append(Piece(frag, p.style))
                    frag = String()
                if len(cur) > 0:
                    words.append(cur^)
                    cur = List[Piece]()
            else:
                frag += String(c)
        if frag:
            cur.append(Piece(frag, p.style))
    if len(cur) > 0:
        words.append(cur^)

    var out = String(indent)
    var line_len = visible_width(indent)
    var start_len = line_len
    var prev_style = String()
    for w in words:
        var wlen = 0
        var rendered = String()
        for f in w:
            wlen += visible_width(f.text)
            if f.style:
                rendered += f.style + f.text + RESET
            else:
                rendered += f.text
        if line_len > start_len and line_len + 1 + wlen > width:
            out += "\n" + hang
            line_len = visible_width(hang)
            start_len = line_len
        elif line_len > start_len:
            if prev_style and prev_style == w[0].style:
                out += prev_style + " " + RESET
            else:
                out += " "
            line_len += 1
        out += rendered
        line_len += wlen
        prev_style = w[len(w) - 1].style
    return out^
