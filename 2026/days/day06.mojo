from aoc import Input, run, ints_in

from std.collections import Set, Deque
from std.math import sqrt
from std.python import Python

comptime Grid = Dict[Int, Set[Int]]

def parseGrid(input: Input) raises -> Grid:
    var grid = Grid()
    for num in input.ints():
        if num not in grid:
            grid[num] = Set[Int]()

    for line in input.lines():
        var nums = ints_in(line)
        var src = nums[0]
        for num in nums[1:]:
            grid[src].add(num)
            grid[num].add(src)

    return grid^

def findCorners(grid: Grid) -> List[Int]:
    var corners = List[Int]()

    for node in grid.items():
        if len(node.value) == 2:
            corners.append(node.key)

    return corners^

comptime Key = Tuple[Int, Int]
comptime Visited = Dict[Int, Int]


def bfs(grid: Grid, src: Int) raises -> Dict[Int, Int]:
    var queue = Deque[Int]()
    var res = Dict[Int, Int]()

    queue.append(src)
    res[src] = 0

    while len(queue):
        var nx = queue.popleft()
        for neighbor in grid[nx]:
            if neighbor not in res:
                res[neighbor] = res[nx] + 1
                queue.append(neighbor)

    return res^


def findMiddle(grid: Grid) raises -> Optional[Int]:
    var corners = findCorners(grid)

    var distances = List[Dict[Int, Int]]()
    for corner in corners:
        distances.append(bfs(grid, corner))

    for node in grid.keys():
        var dist = distances[0][node]
        for i in range(1,4):
            if dist != distances[i][node]:
                break
        else:
            return node


    return None

def part1(input: Input) raises -> String:
    var grid = parseGrid(input)
    return String(findMiddle(grid).value())

comptime ExCord1 = (11,20)
comptime ExCord2 = (10,22)
comptime ExCord3 = (12,20)

comptime RlCord1 = (47,30)
comptime RlCord2 = (29,59)
comptime RlCord3 = (56,35)

comptime ExRef = 7
comptime RlRef = 2026

comptime ExVerts = [ExCord1, ExCord2, ExCord3]
comptime RlVerts = [RlCord1, RlCord2, RlCord3]

def localPos(dA: Dict[Int, Int], dB: Dict[Int, Int], node: Int, n: Int) raises -> Tuple[Int, Int]:
    var r = (dA[node] + dB[node] - (n - 1)) // 2
    var c = (dA[node] - dB[node] + (n - 1)) // 2
    return (r, c)


def orient(p: Tuple[Int, Int], o: Int) -> Tuple[Int, Int]:
    var u = p[0]
    var v = p[1]
    if o & 1 == 1:
        u, v = v, u
    if o & 2 == 2:
        u = -u
    if o & 4 == 4:
        v = -v
    return (u, v)


def findTargetNodePos(grid: Grid, known: Array[Tuple[Int, Int], 3], target: Int) raises -> Tuple[Int, Int]:
    var n = sqrt(len(grid))
    var corners = findCorners(grid)
    var a = corners[0]
    var dA = bfs(grid, a)
    var b = -1
    for c in corners[1:]:
        if dA[c] == n - 1:
            b = c
            break
    var dB = bfs(grid, b)

    var l1 = localPos(dA, dB, 1, n)
    for o in range(8):
        var o1 = orient(l1, o)
        var tx = known[0][0] - o1[0]
        var ty = known[0][1] - o1[1]
        for i in range(1, 3):
            var oi = orient(localPos(dA, dB, i + 1, n), o)
            if oi[0] + tx != known[i][0] or oi[1] + ty != known[i][1]:
                break
        else:
            var ot = orient(localPos(dA, dB, target, n), o)
            return (ot[0] + tx, ot[1] + ty)

    raise Error("no orientation matches the known anchors")


def part2(input: Input) raises -> String:
    var grid = parseGrid(input)
    var p = ExRef
    var verts = materialize[ExVerts]()
    if len(grid) > 10 :
        p = RlRef
        verts = materialize[RlVerts]()

    var coords = findTargetNodePos(grid, verts, p)
    return "{0},{1}".format(coords[0], coords[1])


def main() raises:
    run(part1, part2, day=6)
