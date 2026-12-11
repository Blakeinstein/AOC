from aoc import Input, run
from std.collections import Set

@fieldwise_init
struct Cond(Copyable):
    var op: Int
    var isGt: Bool

    def __call__(self, acc: Int) -> Bool:
        return acc > self.op if self.isGt else acc < self.op

comptime Range = Tuple[Int, Int]

@fieldwise_init
struct Ins(Copyable):
    var neg: Bool
    var op: Int
    var cond: Optional[Cond]

    def __call__(self, acc: Int) -> Int:
        var next = acc
        if self.cond and not self.cond.value()(next):
            return next
        if self.neg:
            next = -next

        return next + self.op

    def possible(self, range: Range) -> List[Range]:
        var out = List[Range]()
        var low, high = range
        var nlow, nhigh = (self.op - high, self.op - low) if self.neg else (low - self.op, high - self.op)

        if self.cond:
            ref cond = self.cond.value()
            if cond.isGt:
                high = min(high, cond.op)
                nlow = max(nlow, cond.op + 1)
            else:
                low = max(low, cond.op)
                nhigh = min(nhigh, cond.op - 1)

            if low <= high:
                out.append((low, high))
            if nlow <= nhigh:
                out.append((nlow, nhigh))
        else:
            out.append((nlow, nhigh))

        return out^


comptime ACC = "acc"

def parseInput(input: Input) raises -> List[Ins]:
    var out = List[Ins]()
    for line in input.lines():
        var words = line.split(" ")
        var cond: Optional[Cond] = None
        if len(words) > 5:
            cond = Cond(Int(words[8]), words[7] == ">")

        var neg = words[3] == "-" and words[4] == ACC
        var op = Int(words[2]) if words[2] != ACC else Int(words[4])
        out.append(Ins(neg, op, cond^))


    return out^

def part1(input: Input) raises -> String:
    var acc = 2026
    var inp = parseInput(input)

    for ins in inp:
        acc = ins(acc)
    return String(acc)

def merge(r1: Range, r2: Range) -> Optional[Range]:
    var l, r = (r1, r2) if r1[0] < r2[0] else (r2, r1)

    if l[1] < r[0] - 1:
        return None

    return (l[0], max(l[1], r[1]))


def part2(input: Input) raises -> String:
    var ranges: List[Range] = [(2026, 2026)]
    var inp = parseInput(input)

    for ref ins in reversed(inp):
        var next: List[Range] = []

        for curr in ranges:
            next.extend(ins.possible(curr))

        sort(next, lambda (a: Range, b: Range) -> Bool : a[0] < b[0])
        ranges.clear()

        var r1 = next[0]
        for i in range(1, len(next)):
            var r2 = next[i]
            match merge(r1, r2):
                case .some(m):
                    r1 = m
                case _:
                    ranges.append(r1)
                    r1 = r2
        ranges.append(r1)


    var count = 0
    for r in ranges:
        count += r[1] - r[0] + 1

    return String(count)


def main() raises:
    run(part1, part2, day=11)
