from term import (
    Piece,
    wrap_pieces,
    RESET,
    BOLD,
    DIM,
    GREEN,
    YELLOW,
    GOLD,
    EM,
    CODE_BG,
    LINK,
)

comptime TEXT = 0
comptime OPEN = 1
comptime CLOSE = 2


@fieldwise_init
struct Tok(Copyable):
    var kind: Int
    var name: String
    var cls: String
    var text: String


def _is_space(c: UInt8) -> Bool:
    return c == 32 or c == 9 or c == 10 or c == 13


def _lower(s: StringSpan) -> String:
    return String(s).lower()


def _entity(ent: String) -> String:
    if ent == "lt":
        return "<"
    if ent == "gt":
        return ">"
    if ent == "amp":
        return "&"
    if ent == "quot":
        return '"'
    if ent == "apos":
        return "'"
    if ent == "nbsp":
        return " "
    if ent.startswith("#") and ent.byte_length() > 1:
        var hex = ent.startswith("#x") or ent.startswith("#X")
        var base = 16 if hex else 10
        var cp = 0
        for c in ent.as_bytes()[2 if hex else 1 :]:
            var v: Int
            if c >= UInt8(ord("0")) and c <= UInt8(ord("9")):
                v = Int(c - UInt8(ord("0")))
            elif hex and c >= UInt8(ord("a")) and c <= UInt8(ord("f")):
                v = Int(c - UInt8(ord("a"))) + 10
            elif hex and c >= UInt8(ord("A")) and c <= UInt8(ord("F")):
                v = Int(c - UInt8(ord("A"))) + 10
            else:
                return ""
            cp = cp * base + v
        if cp > 0 and cp < 0x110000:
            return chr(cp)
    return ""


def decode_entities(s: StringSpan) -> String:
    if "&" not in s:
        return String(s)
    var src = String(s)
    var out = String()
    var pos = 0
    while True:
        var amp = src.find("&", pos).or_else(-1)
        if amp < 0:
            out += src[byte=pos:]
            break
        out += src[byte=pos:amp]
        var semi = src.find(";", amp).or_else(-1)
        var rep = String()
        if semi > 0 and semi - amp <= 10:
            rep = _entity(String(src[byte = amp + 1 : semi]))
        if rep:
            out += rep
            pos = semi + 1
        else:
            out += "&"
            pos = amp + 1
    return out^


def _attr(tag: StringSpan, name: String) -> String:
    var lower = _lower(tag)
    var key = name + "="
    var i = lower.find(key).or_else(-1)
    while i > 0 and not _is_space(lower.as_bytes()[i - 1]):
        i = lower.find(key, i + 1).or_else(-1)
    if i < 0:
        return ""
    var j = i + key.byte_length()
    var b = tag.as_bytes()
    if j >= len(b):
        return ""
    var q = b[j]
    if q == UInt8(ord('"')) or q == UInt8(ord("'")):
        var end = j + 1
        while end < len(b) and b[end] != q:
            end += 1
        return decode_entities(tag[byte = j + 1 : end])
    var end = j
    while end < len(b) and not _is_space(b[end]) and b[end] != UInt8(ord(">")):
        end += 1
    return decode_entities(tag[byte=j:end])


def tokenize(html: String) -> List[Tok]:
    var toks = List[Tok]()
    var b = html.as_bytes()
    var n = len(b)
    var i = 0
    var text_start = 0
    while i < n:
        if b[i] != UInt8(ord("<")):
            i += 1
            continue
        if i > text_start:
            toks.append(Tok(TEXT, "", "", decode_entities(html[byte=text_start:i])))
        if html[byte = i : min(i + 4, n)] == "<!--":
            var end = html.find("-->", i + 4).or_else(-1)
            i = n if end < 0 else end + 3
            text_start = i
            continue
        var j = i + 1
        var quote = UInt8(0)
        while j < n:
            var c = b[j]
            if quote != 0:
                if c == quote:
                    quote = 0
            elif c == UInt8(ord('"')) or c == UInt8(ord("'")):
                quote = c
            elif c == UInt8(ord(">")):
                break
            j += 1
        var raw = html[byte = i + 1 : j]
        i = j + 1
        text_start = i
        if raw.startswith("!") or raw.startswith("?"):
            continue
        var closing = raw.startswith("/")
        var k = 1 if closing else 0
        var rb = raw.as_bytes()
        var name_start = k
        while k < len(rb) and not _is_space(rb[k]) and rb[k] != UInt8(ord("/")):
            k += 1
        var name = _lower(raw[byte=name_start:k])
        if closing:
            toks.append(Tok(CLOSE, name, "", ""))
            continue
        toks.append(Tok(OPEN, name, _attr(raw, "class"), _attr(raw, "href")))
        if name == "script" or name == "style":
            var end = html.find("</" + name, i).or_else(-1)
            i = n if end < 0 else end
            text_start = i
    if text_start < n:
        toks.append(Tok(TEXT, "", "", decode_entities(html[byte=text_start:n])))
    return toks^


def text_of(toks: List[Tok], tag: String) -> String:
    var out = String()
    var depth = 0
    for t in toks:
        if t.kind == OPEN and t.name == tag:
            depth += 1
        elif t.kind == CLOSE and t.name == tag:
            depth -= 1
            out += "\n"
        elif t.kind == TEXT and depth > 0:
            out += t.text
    return out^


def known_answers(html: String) -> List[String]:
    var toks = tokenize(html)
    var out = List[String]()
    var in_p = False
    var p_text = String()
    var code = String()
    var in_code = False
    for t in toks:
        if t.kind == OPEN and t.name == "p":
            in_p, p_text, code = True, String(), String()
        elif t.kind == CLOSE and t.name == "p":
            if in_p and "Your puzzle answer was" in p_text:
                out.append(code)
            in_p = False
        elif t.kind == OPEN and t.name == "code":
            in_code = True
        elif t.kind == CLOSE and t.name == "code":
            in_code = False
        elif t.kind == TEXT and in_p:
            p_text += t.text
            if in_code:
                code += t.text
    return out^


def puzzle_title(html: String) -> String:
    var toks = tokenize(html)
    var capture = False
    var title = String()
    for t in toks:
        if t.kind == OPEN and t.name == "h2":
            capture = True
        elif t.kind == CLOSE and t.name == "h2" and capture:
            break
        elif t.kind == TEXT and capture:
            title += t.text
    return String(title.strip())


struct _Inline:
    var em: Int
    var star: Int
    var code: Int
    var link: Int

    def __init__(out self):
        self.em, self.star, self.code, self.link = 0, 0, 0, 0

    def style(self) -> String:
        var s = String()
        if self.code > 0:
            s += CODE_BG
        if self.star > 0:
            s += GOLD
        elif self.em > 0:
            s += EM
        if self.link > 0 and self.code == 0:
            s += LINK
        return s^

    def update(mut self, t: Tok) -> Bool:
        var d = 1 if t.kind == OPEN else -1
        if t.name == "em":
            if t.kind == OPEN and "star" in t.cls:
                self.star += 1
            elif t.kind == CLOSE and self.star > 0 and self.em == 0:
                self.star -= 1
            else:
                self.em = max(0, self.em + d)
            return True
        if t.name == "code":
            self.code = max(0, self.code + d)
            return True
        if t.name == "a":
            self.link = max(0, self.link + d)
            return True
        return t.name == "span" or t.name == "b" or t.name == "i" or t.name == "s"


def _render_pre(pieces: List[Piece]) -> String:
    var lines = List[List[Piece]]()
    lines.append(List[Piece]())
    for p in pieces:
        var parts = p.text.split("\n")
        for k in range(len(parts)):
            if k > 0:
                lines.append(List[Piece]())
            if parts[k]:
                lines[len(lines) - 1].append(Piece(String(parts[k]), p.style))
    while len(lines) > 0 and len(lines[len(lines) - 1]) == 0:
        _ = lines.pop()
    var width = 0
    for line in lines:
        var w = 0
        for p in line:
            w += _cp_len(p.text)
        width = max(width, w)
    var out = String()
    for line in lines:
        var w = 0
        out += "    " + CODE_BG + " "
        for p in line:
            out += p.style + CODE_BG + p.text + RESET + CODE_BG
            w += _cp_len(p.text)
        out += String(" ") * (width - w + 1) + RESET + "\n"
    return out^


def _cp_len(s: String) -> Int:
    var n = 0
    for _ in s.codepoints():
        n += 1
    return n


def render_puzzle(html: String, width: Int) -> String:
    var toks = tokenize(html)
    var out = String()
    var in_main = False
    var in_article = False
    var block = String()
    var pieces = List[Piece]()
    var fmt = _Inline()
    for t in toks:
        if t.kind == OPEN and t.name == "main":
            in_main = True
            continue
        if t.kind == CLOSE and t.name == "main":
            break
        if not in_main:
            continue

        if t.name == "article":
            in_article = t.kind == OPEN
            continue
        if t.name == "form" or t.name == "script":
            block = ""
            continue

        if t.kind == OPEN and (t.name == "p" or t.name == "li" or t.name == "pre" or t.name == "h2"):
            block = t.name if in_article else ("main-p" if t.name == "p" else "")
            pieces = List[Piece]()
            fmt = _Inline()
            continue
        if t.kind == CLOSE and block and (t.name == "p" or t.name == "li" or t.name == "pre" or t.name == "h2"):
            if block == "h2":
                var title = String()
                for p in pieces:
                    title += p.text
                if out:
                    out += "\n"
                out += GOLD + String(title.strip()) + RESET + "\n\n"
            elif block == "p":
                out += wrap_pieces(pieces, width) + "\n\n"
            elif block == "li":
                out += wrap_pieces(pieces, width, "  • ", "    ") + "\n"
            elif block == "pre":
                out += _render_pre(pieces) + "\n"
            elif block == "main-p":
                var txt = String()
                for p in pieces:
                    txt += p.text
                if "Your puzzle answer was" in txt or "puzzle are complete" in txt:
                    for ref p in pieces:
                        p.style = GREEN + p.style
                    out += wrap_pieces(pieces, width) + "\n\n"
            block = ""
            continue
        if t.kind == CLOSE and t.name == "ul":
            out += "\n"
            continue
        if fmt.update(t):
            continue
        if t.kind == TEXT and block:
            pieces.append(Piece(t.text, fmt.style()))
    return out^


@fieldwise_init
struct YearStars(Copyable):
    var year: Int
    var stars: Int


def parse_events(html: String) -> Tuple[String, List[YearStars]]:
    var toks = tokenize(html)
    var user = String()
    var years = List[YearStars]()
    var in_user = False
    var div_depth = 0
    var event_depth = -1
    var buf = String()
    for t in toks:
        if t.name == "div":
            if t.kind == OPEN:
                div_depth += 1
                if t.cls == "user":
                    in_user = True
                if "eventlist-event" in t.cls:
                    event_depth = div_depth
                    buf = String()
            else:
                if event_depth == div_depth:
                    var yr = 0
                    var stars = 0
                    var nums = _numbers(buf)
                    if len(nums) > 0:
                        yr = nums[0]
                    if len(nums) > 1 and "*" in buf:
                        stars = nums[1]
                    if yr > 2000:
                        years.append(YearStars(yr, stars))
                    event_depth = -1
                in_user = False
                div_depth -= 1
            continue
        if t.kind == OPEN and t.name == "span" and in_user:
            in_user = False
        if t.kind == TEXT:
            if in_user:
                user += t.text
            if event_depth >= 0:
                buf += t.text
    return (String(user.strip()), years^)


def _numbers(s: String) -> List[Int]:
    var out = List[Int]()
    var cur = -1
    for c in s.as_bytes():
        if c >= UInt8(ord("0")) and c <= UInt8(ord("9")):
            cur = (0 if cur < 0 else cur) * 10 + Int(c - UInt8(ord("0")))
        elif cur >= 0:
            out.append(cur)
            cur = -1
    if cur >= 0:
        out.append(cur)
    return out^
