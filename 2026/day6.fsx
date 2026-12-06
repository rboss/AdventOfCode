#load "../Utils.fsx"

open Utils

let input = AdventOfCode.fetchInput (2026, 6)
let example = AdventOfCode.fetchExample (2026, 6)


let rowToConnections (row: string) =
    let [| id; connectionsStr |] = row.Split("-")
    let connectionIds = connectionsStr.Split(",")

    connectionIds |> Seq.collect (fun connId -> [ (id, connId); (connId, id) ])

let part1 lines =
    let connectionsMap =
        lines
        |> Seq.collect rowToConnections
        |> Seq.groupBy fst
        |> Seq.map (fun (key, connSeq) -> key, connSeq |> Seq.map snd |> Seq.toList)
        |> Map.ofSeq

    let rec calculateDistances map distances queue =
        match queue with
        | [] -> distances
        | (id, steps) :: rest ->
            match Map.tryFind id distances with
            | Some dist when steps >= dist -> calculateDistances map distances rest
            | _ ->
                let connections = Map.find id map |> List.map (fun id -> (id, steps + 1))
                calculateDistances map (Map.add id steps distances) (rest @ connections)

    connectionsMap
    |> Map.filter (fun key ids -> List.length ids = 2)
    |> Map.keys
    |> Seq.map (fun key -> (key, 0))
    |> Seq.toList
    |> calculateDistances connectionsMap Map.empty
    |> Map.toSeq
    |> Seq.sortByDescending snd
    |> (Seq.head >> fst >> int)

part1 example

part1 input
