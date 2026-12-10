#load "../Utils.fsx"

open Utils

let input = AdventOfCode.fetchInput (2026, 6)
let example = AdventOfCode.fetchExample (2026, 6)

let rowToConnections (row: string) =
    let [| id; connectionsStr |] = row.Split("-")
    let connectionIds = connectionsStr.Split(",")

    connectionIds |> Seq.collect (fun connId -> [ (id, connId); (connId, id) ])

let calcConnectionsMap lines =
    lines
    |> Seq.collect rowToConnections
    |> Seq.groupBy fst
    |> Seq.map (fun (key, connSeq) -> key, connSeq |> Seq.map snd |> Seq.toList)
    |> Map.ofSeq

let rec calculateDistances map queue =
    let rec next distances queue =
        match queue with
        | [] -> distances
        | (id, steps) :: rest ->
            match Map.tryFind id distances with
            | Some dist when steps >= dist -> next distances rest
            | _ ->
                let connections = Map.find id map |> List.map (fun id -> (id, steps + 1))
                next (Map.add id steps distances) (rest @ connections)

    next Map.empty queue

let part1 lines =
    let connectionsMap = calcConnectionsMap lines

    connectionsMap
    |> Map.filter (fun _ ids -> List.length ids = 2)
    |> Map.keys
    |> Seq.map (fun key -> (key, 0))
    |> Seq.toList
    |> calculateDistances connectionsMap
    |> Map.toSeq
    |> Seq.sortByDescending snd
    |> (Seq.head >> fst >> int)

part1 example

part1 input |> expect 1591

let part2 lines target fixedPoints =
    let connectionsMap = calcConnectionsMap lines

    let cornerDistances =
        connectionsMap
        |> Map.filter (fun key ids -> List.length ids = 2)
        |> Map.keys
        |> Seq.map (fun key -> key, calculateDistances connectionsMap [ (key, 0) ])
        |> Map.ofSeq

    let corners = connectionsMap |> Map.filter (fun _ ids -> List.length ids = 2)
    let cornerKeys = corners |> Map.toList |> List.map fst
    let allCornerPairs = allCombinations cornerKeys

    let width =
        allCornerPairs
        |> List.map (fun (a, b) -> Map.find b cornerDistances[a])
        |> List.min

    let cornerPairs =
        allCornerPairs
        |> List.filter (fun (a, b) -> (Map.find b cornerDistances[a]) = width)

    let findDelta (cornerA, cornerB) (pointId, pointX, pointY) =
        let dA = cornerDistances[cornerA][pointId]
        let dB = cornerDistances[cornerB][pointId]

        let row = (dA + dB - width) / 2
        (dA - row - pointX, row - pointY)

    let findMatchingDelta targetId (point1, point2, point3) (cornerA, cornerB) =
        let deltaA = findDelta (cornerA, cornerB) point1
        let deltaB = findDelta (cornerA, cornerB) point2
        let deltaC = findDelta (cornerA, cornerB) point3

        if (deltaA = deltaB && deltaB = deltaC) then
            Some <| findDelta (cornerA, cornerB) (targetId, fst deltaA, snd deltaA)
        else
            None

    cornerPairs
    |> List.collect (fun (a, b) -> [ a, b; b, a ])
    |> List.choose (findMatchingDelta target fixedPoints)
    |> List.head

part2 input "2026" (("1", 47, 30), ("2", 29, 59), ("3", 56, 35))
|> expect (43, 53)
