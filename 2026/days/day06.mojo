from aoc import Input, run, ints_in

from std.collections import Set, Deque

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
comptime ExCord3 = (12,22)

comptime RlCord1 = (47,30)
comptime RlCord2 = (29,59)
comptime RlCord3 = (56,35)

comptime ExRef = 7
comptime RlRef = 2026

comptime ExVerts = [ExCord1, ExCord2, ExCord3]
comptime RlVerts = [RlCord1, RlCord2, RlCord3]

def calcPoint(triangle: Array[Tuple[Int, Int], 3], distances: Array[Int, 3]) -> Tuple[Int, Int]:
    var x1, y1 = triangle[0]
    var x2, y2 = triangle[1]
    var x3, y3 = triangle[2]

    var r1 = distances[0]
    var r2 = distances[1]
    var r3 = distances[2]

    print(triangle, distances)

    var a = 2*(x2 - x1)
    var b = 2*(y2 - y1)
    var c = r1^2 - r2^2 - x1^2 + x2^2 - y1^2 + y2^2
    var d = 2*(x3 - x2)
    var e = 2*(y3 - y2)
    var f = r2^2 - r3^2 - x2^2 + x3^2 - y2^2 + y3^2

    var x = (c*e - f*b)/(a*e - b*d)
    var y = (a*f - c*d)/(a*e - b*d)

    return (x, y)


def part2(input: Input) raises -> String:
    var grid = parseGrid(input)
    var p = ExRef
    var verts = materialize[ExVerts]()
    if len(grid) > 10 :
        p = RlRef
        verts = materialize[RlVerts]()

    var distances = [
        bfs(grid, 1),
        bfs(grid, 2),
        bfs(grid, 3)
    ]

    var refDistances = [
        distances[0][p],
        distances[1][p],
        distances[2][p]
    ]

    var cords = calcPoint(verts, refDistances)
    return String(cords)


def main() raises:
    run(part1, part2, day=6)
