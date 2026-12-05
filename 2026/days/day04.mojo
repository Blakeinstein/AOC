from aoc import Input, run

comptime WildCard = '?'.as_bytes()[0]

def isSame(first: UInt8, second: UInt8) -> Bool:
    return first == WildCard or second == WildCard or first == second

def checkRepeating(barcode: String, count: Int) raises -> Bool:
    var n = barcode.byte_length()
    if n == count:
        return True
    var temp = List(barcode.as_bytes())
    var subString = List(temp[0:count])


    for i in range(count, n):
        var idx = i % count
        var rf = temp[i]
        if not isSame(subString[idx], rf):
            return False
        if rf != WildCard:
            subString[idx] = rf

    return True


def minInstruction(barcode: String) raises -> Int:
    # print(barcode)
    var count = 1

    while not checkRepeating(barcode, count):
        count += 1

    return count



def part1(input: Input) raises -> String:
    var total = 0
    for line in input.lines():
        var steps = minInstruction(line)
        total += steps
    return String(total)


def part2(input: Input) raises -> String:
    return String(minInstruction("".join(input.lines())))


def main() raises:
    run(part1, part2, day=4)
