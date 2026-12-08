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

part1 input |> expect 1591


let connectionsMap =
    input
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

let findPath map start stop =
    let rec next visited queue =
        match queue with
        | [] -> failwith "Could not find target"
        | (id, path) :: rest ->
            // printfn "current: %s, %A" id path

            if id = stop then
                path
            else
                match Map.tryFind id visited with
                | Some savedPath when List.length path >= List.length savedPath -> next visited rest
                | _ ->
                    let connections = Map.find id map |> List.map (fun id -> id, (id :: path))
                    next (Map.add id path visited) (rest @ connections)

    let intialQueue =
        (Map.find (start) map |> List.map (fun id -> id, (id :: [ start ])))

    next Map.empty intialQueue

let path = findPath connectionsMap "42" "368"

let cornerDistances =
    connectionsMap
    |> Map.filter (fun key ids -> List.length ids = 2)
    |> Map.keys
    |> Seq.map (fun key -> calculateDistances connectionsMap Map.empty [ (key, 0) ])
    |> Seq.toList

let corners = connectionsMap |> Map.filter (fun key ids -> List.length ids = 2)

cornerDistances |> List.map (Map.find "368")

// "1181", "1537"
// ("42", "368")

let middle = "1591"

connectionsMap |> Map.find middle

cornerDistances |> List.map (fun mp -> Map.find "1171" mp)



// The light with ID 1 goes at coordinates 47,30.
// The light with ID 2 goes at coordinates 29,59.
// The light with ID 3 goes at coordinates 56,35.



// 4--9--2
// |  |  |
// 1--6--5
// |  |  |
// 3--8--7

// 4--9--2--2--5
// |  |  |  |  |
// 1--6--5--1--8
// |  |  |  |  |
// 3--8--7--2--3
// |  |  |  |  |
// 1--6--5--1--8


#r "nuget: ScottPlot"

open ScottPlot

let xs = [| 1.0; 2.0; 3.0; 4.0; 5.0 |]
let ys = [| 3.0; 4.0; 9.0; 16.0; 25.0 |]

let plt = Plot()
plt.Add.Scatter(xs, ys) |> ignore
plt.SavePng("coordinates.png", 600, 400) |> ignore
