from aoc import Input, run, Grid

comptime NDoor = UInt8(ord("N"))
comptime EDoor = UInt8(ord("E"))
comptime SDoor = UInt8(ord("S"))
comptime WDoor = UInt8(ord("W"))
comptime DOT = UInt8(ord("."))
comptime TKey = UInt8(ord("T"))
comptime INF = 1 << 60


@fieldwise_init
struct Transition(Copyable, ImplicitlyCopyable):
    var fromDir: UInt8
    var toDir: UInt8
    var cost: Int


@fieldwise_init
struct State(Copyable, ImplicitlyCopyable):
    var r: Int
    var c: Int
    var d: UInt8


comptime Depth = Dict[UInt8, List[Transition]]


@fieldwise_init
struct Mazes(Copyable):
    var recursive: Dict[UInt8, Grid]
    var mundane: Dict[UInt8, Grid]
    var h: Int
    var w: Int


def parseMazes(input: Input) raises -> Mazes:
    var recursive = Dict[UInt8, Grid]()
    var mundane = Dict[UInt8, Grid]()
    for room in input.text.split("\n\n\n"):
        var parts = room.split("\n\n")
        if len(parts) < 3:
            continue
        var name = parts[0].as_bytes()[6]
        recursive[name] = Grid(text=parts[1])
        mundane[name] = Grid(text=parts[2])
    var h = mundane[TKey].height
    var w = mundane[TKey].width
    return Mazes(recursive^, mundane^, h, w)


def initialDepth() -> Depth:
    var depth = Dict[UInt8, List[Transition]]()
    var dot = List[Transition]()
    for d1 in [NDoor, EDoor, SDoor, WDoor]:
        for d2 in [NDoor, EDoor, SDoor, WDoor]:
            if d2 != d1:
                dot.append(Transition(d1, d2, 1))
    depth[DOT] = dot^
    return depth^


def doorRow(d: UInt8, h: Int) -> Int:
    if d == NDoor:
        return 0
    if d == SDoor:
        return h - 1
    return h // 2


def doorCol(d: UInt8, w: Int) -> Int:
    if d == WDoor:
        return 0
    if d == EDoor:
        return w - 1
    return w // 2


def dirDr(d: UInt8) -> Int:
    if d == NDoor:
        return -1
    if d == SDoor:
        return 1
    return 0


def dirDc(d: UInt8) -> Int:
    if d == EDoor:
        return 1
    if d == WDoor:
        return -1
    return 0


def flipDir(d: UInt8) -> UInt8:
    if d == NDoor:
        return SDoor
    if d == SDoor:
        return NDoor
    if d == EDoor:
        return WDoor
    return EDoor


def doorIdx(d: UInt8) -> Int:
    if d == NDoor:
        return 0
    if d == EDoor:
        return 1
    if d == SDoor:
        return 2
    return 3


def hasEntry(depth: Depth, cell: UInt8, side: UInt8) -> Bool:
    for t in depth.get(cell, List[Transition]()):
        if t.fromDir == side:
            return True
    return False


def navigate(
    mazes: Dict[UInt8, Grid],
    depth: Depth,
    h: Int,
    w: Int,
) raises -> Depth:
    var nextDepth = Dict[UInt8, List[Transition]]()
    var doors = [NDoor, EDoor, SDoor, WDoor]

    for item in mazes.items():
        var name = item.key
        ref maze = item.value
        var doorOut = List[Transition]()

        for dEntry in doors:
            var dist = List[Int](length=h * w * 4, fill=INF)
            var sr = doorRow(dEntry, h)
            var sc = doorCol(dEntry, w)
            dist[(sr * w + sc) * 4 + doorIdx(dEntry)] = 0

            var queue = List[State]()
            queue.append(State(sr, sc, dEntry))
            var qi = 0
            while qi < len(queue):
                var st = queue[qi]
                qi += 1
                var base = dist[(st.r * w + st.c) * 4 + doorIdx(st.d)]
                var cellPaths = depth.get(
                    maze.cells[st.r * w + st.c], List[Transition]()
                )
                for t in cellPaths:
                    if t.fromDir != st.d:
                        continue
                    var r2 = st.r + dirDr(t.toDir)
                    var c2 = st.c + dirDc(t.toDir)
                    if r2 < 0 or r2 >= h or c2 < 0 or c2 >= w:
                        continue
                    var fd = flipDir(t.toDir)
                    if not hasEntry(depth, maze.cells[r2 * w + c2], fd):
                        continue
                    var cand = base + t.cost
                    var si2 = (r2 * w + c2) * 4 + doorIdx(fd)
                    if cand < dist[si2]:
                        dist[si2] = cand
                        queue.append(State(r2, c2, fd))

            for dExit in doors:
                if dExit == dEntry:
                    continue
                var xr = doorRow(dExit, h)
                var xc = doorCol(dExit, w)
                var exit_paths = depth.get(
                    maze.cells[xr * w + xc], List[Transition]()
                )
                var best = INF
                for t in exit_paths:
                    if t.fromDir != dExit:
                        continue
                    var arrive = dist[(xr * w + xc) * 4 + doorIdx(t.toDir)]
                    if arrive < INF:
                        var cand = arrive + t.cost
                        if cand < best:
                            best = cand
                if best < INF:
                    doorOut.append(Transition(dEntry, dExit, best))

        if len(doorOut) > 0:
            nextDepth[name] = doorOut^

    return nextDepth^


def wToE(depth: Depth) raises -> Int:
    for t in depth.get(TKey, List[Transition]()):
        if t.fromDir == WDoor and t.toDir == EDoor:
            return t.cost - 1
    raise Error("no W->E route through T")


def part1(input: Input) raises -> String:
    var mazes = parseMazes(input)
    var depth = navigate(mazes.mundane, initialDepth(), mazes.h, mazes.w)
    for _ in range(8):
        depth = navigate(mazes.recursive, depth, mazes.h, mazes.w)
    var t_only = Dict[UInt8, Grid]()
    t_only[TKey] = mazes.recursive[TKey].copy()
    depth = navigate(t_only, depth, mazes.h, mazes.w)
    return String(wToE(depth))


def part2(input: Input) raises -> String:
    return "Not Required"


def main() raises:
    run(part1, part2, day=12)
