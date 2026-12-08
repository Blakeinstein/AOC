from aoc import Input, run

@fieldwise_init
struct Pass:
    var seed: List[UInt8]
    var pos: Int
    var length: Int

def parseInput(input: Input) raises -> Pass:
    var lines = input.lines()

    return Pass(
        seed=List(String(lines[0].split(": ")[1]).bytes()),
        pos=Int(lines[1].split(": ")[1]),
        length=Int(lines[2].split(": ")[1])
    )

def getRange(i: Int) -> Int:
    var n = 1
    while (n * (n + 1)) < (2 * i):
        n += 1
    return n

def f(n: Int) -> Int:
    return n * (n+1) / 2

def getChar(inp: Pass, index: Int) -> UInt8:
    var n = len(inp.seed)
    if index < n:
        return inp.seed[index]
    var offset = index - n + 1
    var x = getRange(offset)
    var act = 2*x - offset + f(x-1) - 1

    return getChar(inp, act)


def part1(input: Input) raises -> String:
    var res = List[UInt8]()
    var inp = parseInput(input)

    for i in range(inp.length):
        var idx = inp.pos + i - 1
        res.append(getChar(inp, idx))

    return String(from_utf8=res)

def part2(input: Input) raises -> String:
    var res = List[UInt8]()
    var inp = parseInput(input)

    inp.pos += 10**14

    for i in range(inp.length):
        var idx = inp.pos + i - 1
        res.append(getChar(inp, idx))

    return String(from_utf8=res)


def main() raises:
    run(part1, part2, day=8)
