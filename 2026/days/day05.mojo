from aoc import Input, run
from std.utils import Variant
from std.collections import Set
from std.random import random

trait Ins(Movable):
    def apply(self, disp: Int) raises -> Int:
        ...

@fieldwise_init
struct Add(Ins):
    var val: Int

    def apply(self, disp: Int) -> Int:
        if disp == 0 or disp > 999:
            return self.val


        return disp * 10 + self.val

@fieldwise_init
struct Mul(Ins):
    var val: Int

    def apply(self, disp: Int) -> Int:
        var res = disp * self.val

        if res > 9999:
            return disp

        return res

@fieldwise_init
struct Div(Ins):
    var val: Int

    def apply(self, disp: Int) -> Int:
        return disp / self.val

@fieldwise_init
struct Move(Ins):
    var varA: UInt8
    var varB: UInt8


    def apply(self, disp: Int) raises -> Int:
        return Int(
            String(
                from_utf8=[
                    self.varB if x == self.varA else x for x in String(disp).bytes()
                ]
            )
        )

struct Oct(Ins):
    def __init__(out self):
        pass

    def apply(self, disp: Int) raises -> Int:
        var res = Int(oct(disp)[byte=2:])
        if res > 9999:
            return disp
        return res


struct Bksp(Ins):
    def __init__(out self):
        pass

    def apply(self, disp: Int) -> Int:
        return disp / 10

comptime Op = Variant[Add, Mul, Div, Move, Oct, Bksp]

def applyOp(op: Op, disp: Int) raises -> Int:
    if op.isa[Add]():
        return op[Add].apply(disp)
    elif op.isa[Mul]():
        return op[Mul].apply(disp)
    elif op.isa[Div]():
        return op[Div].apply(disp)
    elif op.isa[Move]():
        return op[Move].apply(disp)
    elif op.isa[Oct]():
        return op[Oct].apply(disp)
    else:
        return op[Bksp].apply(disp)

def parseInput(out list: List[Op], words: List[String]) raises:
    list = []

    for word in words:
        if "bksp" in word:
            list.append(Bksp())
            continue
        if "oct" in word:
            list.append(Oct())
            continue


        var n = word.byte_length()
        var temp = word.as_bytes()
        if "->" in word:
            list.append(
                Move(temp[1], temp[n-2])
            )
            continue


        if "/" in word:
            # [/8]

            list.append(Div(Int(word[byte=2:n-1])))
            continue


        if "*" in word:
            # [*8]
            list.append(Mul(Int(word[byte=2:n-1])))
            continue



        list.append(Add(Int(word[byte=1:n-1])))


def part1(input: Input) raises -> String:
    var total = 0
    var ins = parseInput(input.words())

    var visited: Set[Int] = {}
    # var visited = List[Int]()
    for a in range(len(ins)):
        var d1 = applyOp(ins[a], 0)
        visited.add(d1)
        for b in range(len(ins)):
            var d2 = applyOp(ins[b], d1)
            visited.add(d2)
            for c in range(len(ins)):
                var f = applyOp(ins[c], d2)
                visited.add(f)

    for num in visited:
        total += num
    return String(total)


def part2(input: Input) raises -> String:
    var ins = parseInput(input.words())
    var total = 0

    var visited = Set[Int]()
    for target in range(1, 10000):
        if target in visited:
            continue
        var curr = 0
        for _ in range(300000):
            var i = random.random_ui64(0, UInt64(len(ins) - 1))
            curr = applyOp(ins[i], curr)
            visited.add(curr)

            if curr == target:
                break

    for num in visited:
        total += num
    return String(total)


def main() raises:
    run(part1, part2, day=5)
