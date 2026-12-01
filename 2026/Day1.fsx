#load "../Utils.fsx"

open Utils

let part1 lines =
    lines
    |> List.map strToInt
    |> List.countBy id
    |> List.sortByDescending snd
    |> List.take 3
    |> List.map fst
    |> List.reduce (*)

let part2 lines =
    lines
    |> List.map strToInt
    |> List.countBy id
    |> List.sortBy snd
    |> List.take 3
    |> List.map fst
    |> List.reduce (*)


AdventOfCode.fetchExample (2026, 1) |> part1

AdventOfCode.fetchInput (2026, 1) |> part1 |> (=) 294403265

AdventOfCode.fetchExample (2026, 1) |> part2

AdventOfCode.fetchInput (2026, 1) |> part2
