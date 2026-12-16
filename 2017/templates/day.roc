app "day{{DAY}}"
    packages {
        pf: "https://github.com/roc-lang/basic-cli/releases/download/0.20.0/X73hGh05nNTkDHU06FHC0YfFaQB1pimX7gncRcao5mU.tar.br",
    }
    imports [pf.Arg, Aoc]
    provides [main!] to pf

import pf.Arg exposing [Arg]
import Aoc exposing [run!, lines]

part1 : Str -> Result Str Str
part1 = \input ->
    total = List.sum(List.map(lines(input), \_ -> 0))

    Ok(Num.to_str(total))

part2 : Str -> Result Str Str
part2 = \_ ->
    Ok("todo")

main! : List Arg => Result {} [Exit I32 Str]_
main! = \args ->
    run!({ day: {{DAY}}, part1: part1, part2: part2 }, args)

    Ok({})
