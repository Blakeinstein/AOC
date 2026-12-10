@fieldwise_init
struct Point(Copyable, Equatable, Hashable, ImplicitlyCopyable, Writable):
    var x: Int
    var y: Int

    def __add__(self, o: Point) -> Point:
        return Point(self.x + o.x, self.y + o.y)

    def __sub__(self, o: Point) -> Point:
        return Point(self.x - o.x, self.y - o.y)

    def __neg__(self) -> Point:
        return Point(-self.x, -self.y)

    def __mul__(self, k: Int) -> Point:
        return Point(self.x * k, self.y * k)

    def __floordiv__(self, k: Int) -> Point:
        return Point(self.x // k, self.y // k)

    def __str__(self) -> String:
        return String(t"{self.x},{self.y}")

    def manhattan(self, o: Point) -> Int:
        return abs(self.x - o.x) + abs(self.y - o.y)

    def rot_cw(self) -> Point:
        return Point(-self.y, self.x)

    def rot_ccw(self) -> Point:
        return Point(self.y, -self.x)

    def neighbors4(self) -> List[Point]:
        var out = List[Point]()
        for d in dirs4():
            out.append(self + d)
        return out^

    def neighbors8(self) -> List[Point]:
        var out = List[Point]()
        for d in dirs8():
            out.append(self + d)
        return out^


comptime UP = Point(0, -1)
comptime RIGHT = Point(1, 0)
comptime DOWN = Point(0, 1)
comptime LEFT = Point(-1, 0)
def dirs4() -> List[Point]:
    return [UP, RIGHT, DOWN, LEFT]


def dirs8() -> List[Point]:
    return [
        Point(-1, -1), UP, Point(1, -1),
        LEFT, RIGHT,
        Point(-1, 1), DOWN, Point(1, 1),
    ]


struct Grid(Copyable, Writable):
    var cells: List[UInt8]
    var width: Int
    var height: Int

    def __init__(out self, width: Int, height: Int, fill: UInt8 = UInt8(ord("."))):
        self.width = width
        self.height = height
        self.cells = List[UInt8](length=width * height, fill=fill)

    def __init__(out self, text: StringSpan):
        self.cells = List[UInt8]()
        self.width = 0
        self.height = 0
        for line in text.splitlines():
            var b = line.as_bytes()
            if len(b) == 0:
                continue
            self.width = len(b)
            self.height += 1
            self.cells.extend(b)

    @always_inline
    def in_bounds(self, p: Point) -> Bool:
        return p.x >= 0 and p.y >= 0 and p.x < self.width and p.y < self.height

    @always_inline
    def __getitem__(self, p: Point) -> UInt8:
        return self.cells[p.y * self.width + p.x]

    @always_inline
    def __setitem__(mut self, p: Point, v: UInt8):
        self.cells[p.y * self.width + p.x] = v

    def get(self, p: Point, default: UInt8 = 0) -> UInt8:
        return self[p] if self.in_bounds(p) else default

    def find(self, c: String) -> Optional[Point]:
        var target = c.as_bytes()[0]
        for i in range(len(self.cells)):
            if self.cells[i] == target:
                return Point(i % self.width, i // self.width)
        return None

    def find_all(self, c: String) -> List[Point]:
        var target = c.as_bytes()[0]
        var out = List[Point]()
        for i in range(len(self.cells)):
            if self.cells[i] == target:
                out.append(Point(i % self.width, i // self.width))
        return out^

    def points(self) -> List[Point]:
        var out = List[Point](capacity=len(self.cells))
        for y in range(self.height):
            for x in range(self.width):
                out.append(Point(x, y))
        return out^

    def entries(ref self) -> GridEntries[origin_of(self)]:
        return GridEntries(self)

    def write_to(self, mut w: Some[Writer]):
        for y in range(self.height):
            for x in range(self.width):
                w.write(chr(Int(self.cells[y * self.width + x])))
            if y + 1 < self.height:
                w.write("\n")


struct GridEntries[origin: Origin[mut=False]](Copyable, Iterable, Iterator):
    """Lazily yields (Point, UInt8) for every cell in row-major order."""

    comptime Element = Tuple[Point, UInt8]
    comptime IteratorType[
        iterable_mut: Bool, //, iterable_origin: Origin[mut=iterable_mut]
    ]: Iterator = Self

    var grid: Pointer[Grid, Self.origin]
    var idx: Int

    def __init__(out self, ref [Self.origin] grid: Grid):
        self.grid = Pointer(to=grid)
        self.idx = 0

    def __iter__(ref self) -> Self.IteratorType[origin_of(self)]:
        return self.copy()

    def __next__(mut self) raises StopIteration -> Self.Element:
        ref g = self.grid[]
        if self.idx >= len(g.cells):
            raise StopIteration()
        var i = self.idx
        self.idx += 1
        return (Point(i % g.width, i // g.width), g.cells[i])
