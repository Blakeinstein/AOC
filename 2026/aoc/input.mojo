from std.pathlib import Path


def ints_in(s: StringSpan) raises -> List[Int]:
    var out = List[Int]()
    var b = s.as_bytes()
    var n = len(b)
    var i = 0
    while i < n:
        var neg = False
        if b[i] == UInt8(ord("-")) and i + 1 < n and _is_digit(b[i + 1]):
            neg = i == 0 or not _is_digit(b[i - 1])
            i += 1
        if i < n and _is_digit(b[i]):
            var v = 0
            while i < n and _is_digit(b[i]):
                v = v * 10 + Int(b[i] - UInt8(ord("0")))
                i += 1
            out.append(-v if neg else v)
        else:
            i += 1
    return out^


@always_inline
def _is_digit(c: UInt8) -> Bool:
    return c >= UInt8(ord("0")) and c <= UInt8(ord("9"))


struct Input(Movable):
    var text: String

    def __init__(out self, var text: String):
        self.text = String(text.rstrip("\n"))

    @staticmethod
    def from_file(path: String) raises -> Input:
        return Input(Path(path).read_text())

    def lines(self) -> List[String]:
        var out = List[String]()
        for line in self.text.splitlines():
            out.append(String(line))
        return out^

    def words(self) -> List[String]:
        var out = List[String]()
        for word in self.text.split(" "):
            out.append(String(word))
        return out^

    def blocks(self) raises -> List[String]:
        var out = List[String]()
        for blk in self.text.split("\n\n"):
            out.append(String(blk))
        return out^

    def ints(self) raises -> List[Int]:
        return ints_in(self.text)

    def line_ints(self) raises -> List[List[Int]]:
        var out = List[List[Int]]()
        for line in self.text.splitlines():
            out.append(ints_in(line))
        return out^

    def bytes(self) -> Span[UInt8, origin_of(self.text)]:
        return self.text.as_bytes()
