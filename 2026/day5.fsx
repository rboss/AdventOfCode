#load "../Utils.fsx"

open Utils

let example = "[9] [*9] [/2] [1->9] [oct] [bksp]"

let input = (AdventOfCode.fetchInput(2026, 5)[0])

let parseLine =
    function
    | Regex "^\[\*(\d)\]$" [ Integer d ] -> (fun x -> x * d)
    | Regex "^\[(\d)\]$" [ Integer d ] -> (fun x -> x * 10 + d)
    | Regex "^\[/(\d)\]$" [ Integer d ] -> (fun x -> x / d)
    | Regex "^\[(\d)->(\d)\]$" [ Char c1; Char c2 ] -> (fun x -> x.ToString().Replace(c1, c2) |> int)
    | Regex "^\[bksp\]$" [] -> (fun x -> x / 10)
    | Regex "^\[oct\]$" [] -> (fun x -> System.Convert.ToString(x, 8) |> int)
    | x -> failwithf "not found: %s" x

let part1 (lines: string) =
    let buttons = lines.Split(" ") |> Array.map parseLine

    let permutations =
        seq
            [
                for bF1 in buttons do
                    yield [ bF1 ]

                    for bF2 in buttons do
                        yield [ bF1; bF2 ]
                        for bF3 in buttons -> [ bF1; bF2; bF3 ]
            ]

    permutations
    |> Seq.map (fun fList -> List.fold (fun acc btnF -> btnF acc) 0 fList)
    |> Set.ofSeq
    |> Seq.sum

part1 input |> expect 23444

let part2 (lines: string) =
    let buttons = lines.Split(" ") |> Array.map parseLine

    let arr = Array.create 10000 false

    let rec iterateValues current =
        if current > 9999 then
            ()
        else if arr[current] = true then
            ()
        else
            arr[current] <- true

            buttons
            |> Array.map (fun btnF -> btnF current)
            |> Array.map iterateValues
            |> ignore

    iterateValues 0 |> ignore

    arr |> Array.indexed |> Array.filter (snd) |> Array.sumBy fst

part2 input |> expect 40914088
