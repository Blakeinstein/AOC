app "day01"
    packages {
        pf: "https://github.com/roc-lang/basic-cli/releases/download/0.20.0/X73hGh05nNTkDHU06FHC0YfFaQB1pimX7gncRcao5mU.tar.br",
    }
    imports [pf.Arg, Aoc]
    provides [main!] to pf

import pf.Arg exposing [Arg]
import Aoc exposing [run!]


captcha : Str, U64 -> Str
captcha = \input, step ->
    ds = List.map(Str.to_utf8(Str.trim_end(input)), \b -> Num.to_i64(b - 48))
    n = List.len(ds)

    Num.to_str(
        List.sum(
            List.map_with_index(ds, \d, i ->
                when List.get(ds, Num.rem(i + step, n)) is
                    Ok(d2) -> if d2 == d then d else 0
                    Err(_) -> 0
            ),
        ),
    )

part1 : Str -> Result Str Str
part1 = \input -> Ok(captcha(input, 1))

part2 : Str -> Result Str Str
part2 = \input ->
    n = List.len(Str.to_utf8(Str.trim_end(input)))

    Ok(captcha(input, Num.div_trunc(n, 2)))

main! : List Arg => Result {} [Exit I32 Str]_
main! = \args ->
    run!({ day: 1, part1: part1, part2: part2 }, args)

    Ok({})
