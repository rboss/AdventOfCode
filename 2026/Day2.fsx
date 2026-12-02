#load "../Utils.fsx"

open Utils

let exampleInput = "obbvb"
let input = (AdventOfCode.fetchInput (2026, 2))[0]

let charsToStr (a, b) = string a + string b

let distanceMap =
    "oygbvroygbv"
    |> Seq.toList
    |> List.windowed 6
    |> List.map (fun lst ->
        let c1 = List.last lst
        lst |> List.mapi (fun index c2 -> (charsToStr (c1, c2), index + 1)))
    |> List.collect id
    |> Map.ofList

let getDistance key = Map.find key distanceMap

let part1 input =
    input
    |> (+) "r"
    |> Seq.pairwise
    |> Seq.map charsToStr
    |> Seq.map getDistance
    |> Seq.sum

let exampleInput2 = "rybryb"

let sortMap = "oygbvr" |> Seq.mapi (fun i c -> (c, i)) |> Map.ofSeq

let part2 input =
    input
    |> Seq.groupBy id
    |> Seq.sortByDescending (fun (c, _) -> Map.find c sortMap)
    |> Seq.collect snd
    |> Seq.append [ 'r' ]
    |> Seq.pairwise
    |> Seq.map charsToStr
    |> Seq.map getDistance
    |> Seq.sum

exampleInput |> part1 |> expect 16
input |> part1 |> expect 3769

exampleInput2 |> part2 |> expect 32
input |> part2 |> expect 6175
