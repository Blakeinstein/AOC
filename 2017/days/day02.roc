app "day2"
    packages {
        pf: "https://github.com/roc-lang/basic-cli/releases/download/0.20.0/X73hGh05nNTkDHU06FHC0YfFaQB1pimX7gncRcao5mU.tar.br",
    }
    imports [pf.Arg, Aoc]
    provides [main!] to pf

import pf.Arg exposing [Arg]
import Aoc exposing [run!, line_ints]

part1 : Str -> Result Str Str
part1 = \input ->
    total =
        List.sum(
            List.map(line_ints(input), \row ->
                when (List.max(row), List.min(row)) is
                    (Ok(max), Ok(min)) -> max - min
                    _ -> 0
            ),
        )

    Ok(Num.to_str(total))

div_pair : List I64 -> Result { bigger : I64, smaller : I64 } [NotFound]
div_pair = \row ->
    has_partner = \a ->
        Result.is_ok(List.find_first(row, \b -> b != a && Num.rem(a, b) == 0))

    bigger = List.find_first(row, has_partner)?
    smaller = List.find_first(row, \b -> b != bigger && Num.rem(bigger, b) == 0)?

    Ok({ bigger: bigger, smaller: smaller })

part2 : Str -> Result Str Str
part2 = \input ->
    total =
        List.sum(
            List.map(line_ints(input), \row ->
                when div_pair(row) is
                    Ok(p) -> Num.div_trunc(p.bigger, p.smaller)
                    Err(_) -> 0
            ),
        )

    Ok(Num.to_str(total))

main! : List Arg => Result {} [Exit I32 Str]_
main! = \args ->
    run!({ day: 2, part1: part1, part2: part2 }, args)

    Ok({})
