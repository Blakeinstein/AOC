from aoc import Input, run, ints_in, Point

from std.utils import Variant
from std.collections import Set

trait Ins(Copyable,Movable):
    pass

@fieldwise_init
struct At(Ins):
    var pos: Point

@fieldwise_init
struct Rel(Ins):
    var relPos: Point
    var refPoint: String

@fieldwise_init
struct Between(Ins):
    var refPoint1: String
    var refPoint2: String

@fieldwise_init
struct BOp(Ins):
    var betPoint: String
    var refPoint: String

comptime LocIns = Variant[At, Rel, Between, BOp]

comptime LocInsSet = Dict[String, List[LocIns]]

def parseLocations(input: Input) raises -> LocInsSet:
    var ins = LocInsSet()
    for line in input.lines():
        var words = List(line.split(" "))
        var coords = ints_in(line)
        var key = String(words[0])
        if key not in ins:
            ins[key] = List[LocIns]()
        if words[2] == "at":
            ins[key].append(At(Point(coords[0], coords[1])))
        elif ',' in words[2]:
            var relKey = String(words[4])
            var p = Point(coords[0], coords[1])
            ins[key].append(Rel(p, relKey))
            if relKey not in ins:
                ins[relKey] = List[LocIns]()
            ins[relKey].append(Rel(-p, key))

        elif words[2] == "between":
            var relKey1 = String(words[3])
            var relKey2 = String(words[5])
            ins[key].append(Between(relKey1, relKey2))

            if relKey1 not in ins:
                ins[relKey1] = List[LocIns]()
            ins[relKey1].append(BOp(key, relKey2))

            if relKey2 not in ins:
                ins[relKey2] = List[LocIns]()
            ins[relKey2].append(BOp(key, relKey1))

    return ins^


def solve(insSet: LocInsSet) raises -> Dict[String, Point]:
    var mem = Dict[String, Point]()

    # seed with absolute positions
    for item in insSet.items():
        for ins in item.value:
            if ins.isa[At]():
                mem[item.key] = ins[At].pos

    var changed = True
    while changed:
        changed = False
        for item in insSet.items():
            if item.key in mem:
                continue
            for ins in item.value:
                if ins.isa[Rel]():
                    if ins[Rel].refPoint in mem:
                        mem[item.key] = mem[ins[Rel].refPoint] + ins[Rel].relPos
                        changed = True
                        break
                elif ins.isa[BOp]():
                    ref val = ins[BOp]
                    if val.betPoint in mem and val.refPoint in mem:
                        mem[item.key] = mem[val.betPoint] * 2 - mem[val.refPoint]
                        changed = True
                        break
                else:
                    ref val = ins[Between]
                    if val.refPoint1 in mem and val.refPoint2 in mem:
                        mem[item.key] = (mem[val.refPoint1] + mem[val.refPoint2]) // 2
                        changed = True
                        break
    return mem^

def solveLinear(insSet: LocInsSet, target: String) raises -> Optional[Point]:
    var idx = Dict[String, Int]()
    for item in insSet.items():
        idx[item.key] = len(idx)
    var n = len(idx)
    var w = n + 2
    var m = List[Float64]()

    def addRow(mut m: List[Float64], w: Int) -> Int:
        for _ in range(w):
            m.append(0.0)
        return len(m) // w - 1

    for item in insSet.items():
        var k = idx[item.key]
        for ins in item.value:
            if ins.isa[At]():
                var r = addRow(m, w)
                m[r * w + k] = 1.0
                m[r * w + n] = Float64(ins[At].pos.x)
                m[r * w + n + 1] = Float64(ins[At].pos.y)
            elif ins.isa[Rel]():
                # each Rel is stored twice (forward + reverse): keep one
                if item.key < ins[Rel].refPoint:
                    var r = addRow(m, w)
                    m[r * w + k] = 1.0
                    m[r * w + idx[ins[Rel].refPoint]] = -1.0
                    m[r * w + n] = Float64(ins[Rel].relPos.x)
                    m[r * w + n + 1] = Float64(ins[Rel].relPos.y)
            elif ins.isa[Between]():
                # 2k - a - b = 0
                var r = addRow(m, w)
                m[r * w + k] = 2.0
                m[r * w + idx[ins[Between].refPoint1]] -= 1.0
                m[r * w + idx[ins[Between].refPoint2]] -= 1.0

    var rows = len(m) // w
    var pivotRow = List[Int]()
    for _ in range(n):
        pivotRow.append(-1)

    var prow = 0
    for col in range(n):
        if prow >= rows:
            break
        var best = prow
        var bestV = abs(m[prow * w + col])
        for r in range(prow + 1, rows):
            var v = abs(m[r * w + col])
            if v > bestV:
                bestV = v
                best = r
        if bestV < 1e-9:
            continue
        if best != prow:
            for j in range(w):
                var t = m[prow * w + j]
                m[prow * w + j] = m[best * w + j]
                m[best * w + j] = t
        var inv = 1.0 / m[prow * w + col]
        for j in range(w):
            m[prow * w + j] *= inv
        for r in range(rows):
            if r == prow:
                continue
            var f = m[r * w + col]
            if abs(f) < 1e-12:
                continue
            for j in range(col, w):
                m[r * w + j] -= f * m[prow * w + j]
        pivotRow[col] = prow
        prow += 1

    var t = idx[target]
    var pr = pivotRow[t]
    if pr < 0:
        return None
    # target must not depend on any free (non-pivot) variable
    for j in range(n):
        if j != t and abs(m[pr * w + j]) > 1e-6:
            return None
    var x = m[pr * w + n]
    var y = m[pr * w + n + 1]
    return Point(Int(round(x)), Int(round(y)))


comptime SHOVEL = "SHOVEL"


def part1(input: Input) raises -> String:
    var insSet = parseLocations(input)

    var mem = solve(insSet)
    if SHOVEL not in mem:
        raise Error("SHOVEL not found")
    var pos = mem[SHOVEL]

    return "{0},{1}".format(pos.x, pos.y)

comptime X = "X"

def part2(input: Input) raises -> String:
    var insSet = parseLocations(input)
    if X not in insSet:
        return "EXAMPLE"

    var location = solveLinear(insSet, X)
    if not location:
        raise Error("X not found")
    ref pos = location.value()

    return "{0},{1}".format(pos.x, pos.y)

def main() raises:
    run(part1, part2, day=7)
