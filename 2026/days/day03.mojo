from aoc import Input, run, Point, Grid

from std.collections import Set

comptime TreeAsByte = '#'.as_bytes()[0]

def part1(input: Input) raises -> String:
    var total = 0
    var map = Grid(input.text)

    var trees = map.find_all('#')

    for i, tree in enumerate(trees):
        for nextTree in trees[i+1:]:
            # Ignore trees behind, we just want the diagnolly opposite.
            if tree.x >= nextTree.x or tree.y >= nextTree.y or (nextTree.x - tree.x) != (nextTree.y - tree.y):
                continue
            if map[Point(tree.x, nextTree.y)] == TreeAsByte and map[Point(nextTree.x, tree.y)] == TreeAsByte:
                total += 1

    return String(total)

def squarePoints(a: Point, b: Point) -> Optional[Tuple[Point, Point]]:
    # Rotation wont lie on the grid if differences are not both odd or even
    if ((b.x - a.x) & 1) != ((b.y - a.y) & 1):
        return None

    # middle
    var mx = Float16(b.x + a.x)/2
    var my = Float16(b.y + a.y)/2
    # perpendicular
    var px = Float16(b.y - a.y)/2
    var py = Float16(b.x - a.x)/2

    return Point(Int(mx-px), Int(my+py)), Point(Int(mx+px), Int(my-py))


def part2(input: Input) raises -> String:
    var total = 0.0
    var map = Grid(input.text)

    var trees = map.find_all('#')

    for i, tree in enumerate(trees):
        for nextTree in trees[i+1:]:
            if tree.x > nextTree.x or tree.y > nextTree.y:
                continue

            var points = squarePoints(tree, nextTree)
            if not points:
                continue

            var a, b = points.value()
            # Diagonal can be on the same vertical/horizontal and will be a duplicate
            var count = 0.5 if tree.x == nextTree.x or tree.y == nextTree.y else 1.0
            if map.get(a) == TreeAsByte and map.get(b) == TreeAsByte:
                total += count

    return String(Int(total))


def main() raises:
    run(part1, part2, day=3)
