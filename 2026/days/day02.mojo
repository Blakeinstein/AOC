from aoc import *

# comptime idxMap = Dict()

comptime sequence = 'roygbv'

def buildIdxMap(out idxMap: Dict[String, Int]):
    idxMap = Dict[String,Int]()
    var i = 0
    for x in sequence:
        idxMap[String(x)] = i
        i += 1

comptime idxMap = buildIdxMap()


def calcSteps(curr: Int, next: Int) -> Int:
    if next <= curr:
        # next char is backwards in the sequence
        return next - curr + 6

    # next char is in the current sequence
    return next-curr

def calcTotalDistance(ins: String) raises -> Int:
    var total = 0

    var curr = 0

    var idxMap = materialize[idxMap]()
    for n in ins:
        var nx = idxMap[String(n)]
        total += calcSteps(curr, nx)
        curr = nx

    return total

def part1(input: Input) raises -> String:
    return String(calcTotalDistance(input.text))


def part2(input: Input) raises -> String:
    var countSet = Dict[String, Int]()
    for x in sequence:
        countSet[String(x)] = 0

    for n in input.text:
        countSet[String(n)] += 1

    var total = 0
    var last = 0

    var idxMap = materialize[idxMap]()
    # We start from red so count rotations on red first
    if countSet['r'] > 0:
        total += countSet['r'] * 6
    # Then go in order of next longest
    for x in 'vbgyo':
        var s = String(x)
        var count = countSet[s]
        if count <= 0:
            # If none exist skip and try next
            continue
        var nx = idxMap[s]
        # Steps to get to next char + number of rotations on same char
        total += calcSteps(last, nx) + ((count - 1) * 6)
        last = nx

    return String(total)


def main() raises:
    run(part1, part2, day=2)
