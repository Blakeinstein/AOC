from aoc import Input, run

def getCountSet(input: Input, out vals: List[Tuple[Int, Int]]) raises :
    var countSet = Dict[Int, Int]()
    for line in input.lines():
        var num = Int(line)
        countSet[num] = countSet.get(num, 0) + 1


    vals = List[Tuple[Int, Int]]()
    for item in countSet.items():
        vals.append((item.key, item.value))

    sort(Span(vals), lambda (a: Tuple[Int, Int], b: Tuple[Int, Int]) -> Bool: a[1] > b[1])


def part1(input: Input) raises -> String:
    var vals = getCountSet(input)
    var total = 1

    for entry in vals[:3]:
        total *= entry[0]

    return String(total)


def part2(input: Input) raises -> String:
    var vals = getCountSet(input)
    var total = 1

    for entry in vals[len(vals) - 3:len(vals)]:
        total *= entry[0]

    return String(total)


def main() raises:
    run(part1, part2, day=1)
