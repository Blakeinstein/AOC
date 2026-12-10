from aoc import Input, run, Grid, Point

from std.collections import Set

struct TracePath:
    comptime H = UInt8(ord("-"))
    comptime V = UInt8(ord("|"))
    comptime F = UInt8(ord("F"))
    comptime S = UInt8(ord("7"))
    comptime L = UInt8(ord("L"))
    comptime J = UInt8(ord("J"))
    comptime O = UInt8(ord("#"))
    comptime U = UInt8(ord('.'))


def pathCost(c: UInt8) -> Int:
    match c:
        case TracePath.V:
            return 2
        case TracePath.H:
            return 3
        case TracePath.F:
            return 5
        case TracePath.S:
            return 7
        case TracePath.L:
            return 11
        case TracePath.J:
            return 13
        case _:
            return 0

def calcCost(grid: Grid) -> Int:
    var cost = 0

    for p in grid.entries():
        cost += pathCost(p[1]) * (1 + p[0].y + 1000*p[0].x)

    return cost

def deduce(grid: Grid, p: Point) raises -> Set[UInt8]:
    var node = grid.get(p, default=TracePath.O)
    if node != TracePath.U:
        return {node}

    var res = {TracePath.H, TracePath.V, TracePath.F, TracePath.S, TracePath.L, TracePath.J}
    if grid.get(Point(p.x - 1, p.y), TracePath.O) in [TracePath.O, TracePath.V, TracePath.S, TracePath.J]:
        res -= {TracePath.H, TracePath.S, TracePath.J}
    elif grid.get(Point(p.x - 1, p.y), TracePath.O) in [TracePath.H, TracePath.F, TracePath.L]:
        res -= {TracePath.V, TracePath.F, TracePath.L}

    if grid.get(Point(p.x + 1, p.y), TracePath.O) in [TracePath.O, TracePath.V, TracePath.F, TracePath.L]:
        res -= {TracePath.H, TracePath.F, TracePath.L}
    elif grid.get(Point(p.x + 1, p.y), TracePath.O) in [TracePath.H, TracePath.S, TracePath.J]:
        res -= {TracePath.V, TracePath.S, TracePath.J}

    if grid.get(Point(p.x, p.y - 1), TracePath.O) in [TracePath.O, TracePath.H, TracePath.L, TracePath.J]:
        res -= {TracePath.V, TracePath.L, TracePath.J}
    elif grid.get(Point(p.x, p.y - 1), TracePath.O) in [TracePath.V, TracePath.F, TracePath.S]:
        res -= {TracePath.H, TracePath.F, TracePath.S}

    if grid.get(Point(p.x, p.y + 1), TracePath.O) in [TracePath.O, TracePath.H, TracePath.F, TracePath.S]:
        res -= {TracePath.V, TracePath.F, TracePath.S}
    elif grid.get(Point(p.x, p.y + 1), TracePath.O) in [TracePath.V, TracePath.L, TracePath.J]:
        res -= {TracePath.H, TracePath.L, TracePath.J}
    return res^

def eagerSolve(mut grid: Grid) raises:
    var change = True
    while change:
        change = False
        for p in grid.points():
            if grid.get(p, TracePath.O) == TracePath.U:
                var possible = deduce(grid, p)
                if len(possible) == 1:
                    grid[p] = List(possible)[0]
                    change = True

def part1(input: Input) raises -> String:
    var grid = Grid(text=input.text)

    eagerSolve(grid)

    return String(calcCost(grid))

def findOpen(grid: Grid) raises -> List[List[Point]]:
    var open = List[List[Point]]()

    var seen = Set[Point]()

    for p in grid.find_all(String(from_utf8=[TracePath.U])):
        if p in seen:
            continue
        var bfs: List[Point] = [p]
        seen.add(p)
        var i = 0
        while i < len(bfs):
            var pr = bfs[i]
            i += 1
            for pn in pr.neighbors4():
                if grid.get(pn, TracePath.O) != TracePath.U or pn in seen:
                    continue
                bfs.append(pn)
                seen.add(pn)

        open.append(bfs^)

    return open^

def findCandidate(mut grid: Grid, area: List[Point], idx: Int, mut working: List[Dict[Point, UInt8]]) raises:
    if idx == len(area):
        working.append({p: grid.get(p, TracePath.O) for p in area})
        return

    var p = area[idx]
    for t in deduce(grid, p):
        grid[p] = t
        findCandidate(grid, area, idx + 1, working)
        grid[p] = TracePath.U

comptime Sol = Dict[Point, UInt8]
comptime CandSol = List[Sol]

def calcNextPos(node: UInt8, p: Point) raises -> Set[Point]:
    match node:
        case TracePath.V:
            return {Point(p.x, p.y - 1), Point(p.x, p.y + 1)}
        case TracePath.H:
            return {Point(p.x - 1, p.y), Point(p.x + 1, p.y)}
        case TracePath.L:
            return {Point(p.x, p.y - 1), Point(p.x + 1, p.y)}
        case TracePath.F:
            return {Point(p.x, p.y + 1), Point(p.x + 1, p.y)}
        case TracePath.S:
            return {Point(p.x, p.y + 1), Point(p.x - 1, p.y)}
        case TracePath.J:
            return {Point(p.x, p.y - 1), Point(p.x - 1, p.y)}
        case _:
            raise Error("Invalid")

def followPath(grid: Grid, mut seen: Set[Point], target: Int, start: Point) raises -> Bool:
    # Iterative version of the recursive DFS (avoids stack overflow on long loops).
    var frames = List[List[Point]]()
    var idxs = List[Int]()
    var via = List[Point]()  # point that led into each non-root frame

    if len(seen) == target:
        return True
    var n0 = grid.get(start, TracePath.O)
    if n0 == TracePath.U:
        return True
    frames.append(List[Point](calcNextPos(n0, start) - seen))
    idxs.append(0)

    while len(frames) > 0:
        var top = len(frames) - 1
        if idxs[top] >= len(frames[top]):
            _ = frames.pop()
            _ = idxs.pop()
            if len(via) > 0:
                seen.remove(via.pop())
            continue
        var pn = frames[top][idxs[top]]
        idxs[top] += 1
        seen.add(pn)
        if len(seen) == target:
            return True
        var node = grid.get(pn, TracePath.O)
        if node == TracePath.U:
            return True
        via.append(pn)
        frames.append(List[Point](calcNextPos(node, pn) - seen))
        idxs.append(0)
    return False


def noShortCycle(mut grid: Grid, target: Int, sol: Sol) raises -> Bool:
    var res = True
    for item in sol.items():
        grid[item.key] = item.value

    for p in sol.keys():
        var seen = Set[Point]()
        if not followPath(grid, seen, target, p):
            res = False
            break
    for p in sol.keys():
        grid[p] = TracePath.U

    return res

def part2(input: Input) raises -> String:
    var grid = Grid(text=input.text)

    eagerSolve(grid)
    var open = findOpen(grid)

    var cand = List[CandSol]()

    var target = grid.width * grid.height - len(grid.find_all("#"))

    for area in open:
        var working = CandSol()
        findCandidate(grid, area, 0, working)
        cand.append(working^)

    var change = True
    while change:
        change = False
        var newCand = List[CandSol]()
        for i in range(len(cand)):
            var next = CandSol()
            for s in cand[i]:
                if noShortCycle(grid, target, s):
                    next.append(s.copy())
            if len(next) == 1:
                for item in next[0].items():
                    grid[item.key] = item.value
                change = True
            else:
                newCand.append(next^)
        cand = newCand^


    return String(calcCost(grid))


def main() raises:
    run(part1, part2, day=9)
