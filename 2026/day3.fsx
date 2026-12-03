#load "../Utils.fsx"

open Utils

let example = (AdventOfCode.fetchExample (2026, 3))

let input = (AdventOfCode.fetchInput (2026, 3))

let rec allCombinations lst =
    match lst with
    | h :: rest -> List.allPairs [ h ] rest @ allCombinations rest
    | [] -> []

let part1 lines =
    let posArr = lines |> array2D |> Array2D.map (fun t -> t = '#')

    let treesArr =
        lines
        |> List.map (fun c ->
            c
            |> Seq.indexed
            |> Seq.choose (fun (i, c) -> if c = '#' then Some i else None)
            |> Seq.toList)
        |> List.toArray

    let height = lines.Length

    treesArr
    |> Array.mapi (fun i arr ->
        allCombinations arr
        |> List.filter (fun (x1, x2) ->
            let dist = x2 - x1
            let compareY = i + dist
            compareY < height && posArr[compareY, x1] && posArr[compareY, x2])
        |> List.length)
    |> Array.sum

part1 input |> expect 364

let part2 lines =
    let posArr = lines |> array2D |> Array2D.map (fun t -> t = '#')

    let posSet =
        lines
        |> Seq.mapi (fun y row ->
            row
            |> Seq.mapi (fun x c -> (y, x), c)
            |> Seq.choose (fun (key, c) -> if c = '#' then Some key else None))
        |> Seq.collect id
        |> Set.ofSeq

    posSet
    |> Seq.collect (fun (y1, x1) ->
        let possiblePos =
            Set.filter (fun (y2, x2) -> x2 > x1 && y2 >= y1 && y2 <= (y1 + x1)) posSet

        possiblePos
        |> Seq.filter (fun (y2, x2) ->
            let dx = x2 - x1
            let dy = y2 - y1

            Array2D.getOrElse posArr (y1 + dx, x1 - dy) false
            && Array2D.getOrElse posArr (y2 + dx, x2 - dy) false))
    |> Seq.length


let example3 =
    """#..#..#
.......
.......
#..#..#
.......
.......
#..#..#"""


part2 (example3.Split("\n") |> Array.toList)
part2 input |> expect 1594
