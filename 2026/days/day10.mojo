from aoc import Input, run, Grid, Point, dirs4

from std.collections.binary_heap import BinaryHeap

comptime Path = UInt8(ord("."))
comptime Crystal = UInt8(ord("#"))

# One multi-source level-BFS, same frontier logic as the old part-1 search.
# dist[i] = steps from the nearest source to cell i, or INF if unreachable.
def bfsFrom(grid: Grid, sources: List[Point]) -> List[Int]:
    var inf = len(grid.cells) + 1
    var dist = List[Int](length=len(grid.cells), fill=inf)
    var stack = List[Point]()
    for s in sources:
        dist[s.y * grid.width + s.x] = 0
        stack.append(s)

    var steps = 0
    while len(stack) > 0:
        steps += 1
        var nextList = List[Point]()
        for next in stack:
            for neighbor in next.neighbors4():
                var i = neighbor.y * grid.width + neighbor.x
                if grid.get(neighbor, Crystal) != Crystal and dist[i] == inf:
                    dist[i] = steps
                    nextList.append(neighbor)
        stack = nextList^
    return dist^

def findMinSteps(grid: Grid, start: Point, end: Point) -> Optional[Int]:
    var dist = bfsFrom(grid, [start])
    var d = dist[end.y * grid.width + end.x]
    if d <= len(grid.cells):
        return d
    return None

def heuristic(grid: Grid, robots: List[Point], shelters: List[Point]) raises -> Int:
    var totalSteps = 0

    for robot in robots:
        for shelter in shelters:
            match findMinSteps(grid, robot, shelter):
                case .some(step):
                    totalSteps += step
                    break
                case _:
                    pass

    return totalSteps

def moveToShelter(grid: Grid) raises -> Int:
    var robots = grid.find_all("@")
    var shelters = grid.find_all("S")

    return heuristic(grid, robots, shelters)


def part1(input: Input) raises -> String:
    var total = 1

    var blocks = input.blocks()

    var grids = [Grid(block) for block in blocks]

    for ref grid in grids:
        total *= moveToShelter(grid)
    return String(total)

def allValid(curr: List[Point], target: List[Point]) -> Bool:
    for p in curr:
        if p not in target:
            return False

    return True

def movePoint(grid: Grid, p: Point, dir: Point) -> Point:
    var n = p + dir
    if grid.get(n, Crystal) != Crystal:
        return n

    return p

@fieldwise_init
struct HeapElement(Comparable, Copyable, Deinitable):
    var fScore: Int
    var gScore: Int
    var points: List[Point]

    def __lt__(self: Self, rhs: Self) -> Bool:
        # Inverted to force BHeap to be min heap
        return rhs.fScore < self.fScore


# dist[i] = steps to the nearest shelter from cell i, or INF if unreachable.
def shelterDistances(grid: Grid, shelters: List[Point]) -> List[Int]:
    return bfsFrom(grid, shelters)

def shelterHeuristic(robots: List[Point], dist: List[Int], width: Int) -> Int:
    # max, not sum: every robot advances on each broadcast step
    var h = 0
    for r in robots:
        var d = dist[r.y * width + r.x]
        if d > h:
            h = d
    return h

def aStar(grid: Grid, start: List[Point], goal: List[Point]) raises -> Int:
    var dist = shelterDistances(grid, goal)
    var width = grid.width
    var openSet = BinaryHeap[HeapElement]()
    var gScores: Dict[List[Point], Int] = {List(start): 0}
    var directions = dirs4()
    var thMax = grid.height * grid.width

    var h0 = shelterHeuristic(start, dist, width)
    if h0 >= thMax:
        raise Error("No Path Found")  # some robot can never reach a shelter
    openSet.push(HeapElement(h0, 0, List(start)))

    while len(openSet) > 0:
        var hTop = openSet.pop()
        var steps = hTop.gScore
        ref current = hTop.points

        if allValid(current, goal):
            return steps
        if steps > gScores.get(current, thMax):
            continue

        for dir in directions:
            var next = [movePoint(grid, robot, dir) for robot in current]
            var tentative = steps + 1

            if tentative < gScores.get(next, thMax):
                var h = shelterHeuristic(next, dist, width)
                gScores[List(next)] = tentative
                if h < thMax:  # unreachable robot: dead state, prune
                    openSet.push(HeapElement(tentative + h, tentative, next^))

    raise Error("No Path Found")

def broadcastToShelter(grid: Grid) raises -> Int:
    var robots = grid.find_all("@")
    var shelters = grid.find_all("S")

    return aStar(grid, robots, shelters)


def part2(input: Input) raises -> String:
    var total = 1

    var blocks = input.blocks()

    var grids = [Grid(block) for block in blocks]

    for ref grid in grids:
        # print(broadcastToShelter(grid))
        total *= broadcastToShelter(grid)
        # break
    return String(total)


def main() raises:
    run(part1, part2, day=10)
