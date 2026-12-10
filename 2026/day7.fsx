// Obs! might have to run this on commandline `dotnet fsi day7.fsx` instead of in interactive window (crashes)

#load "../Utils.fsx"

open Utils

let input = AdventOfCode.fetchInput (2026, 7)
let example = AdventOfCode.fetchExample (2026, 7)

type Instruction =
    | IsAt of string * int * int
    | IsFrom of string * int * int * string
    | IsBetween of string * string * string

let parseRow row =
    match row with
    | Regex "(.*) is at (\d+),(\d+)" [ loc; Integer x; Integer y ] -> loc, IsAt(loc, x, y)
    | Regex "(.*) is ([-+]\d+),([-+]\d+) from (.*)" [ loc; Integer dx; Integer dy; fromLoc ] ->
        loc, IsFrom(loc, dx, dy, fromLoc)
    | Regex "(.*) is between (.*) and (.*)" [ loc; locA; locB ] -> loc, IsBetween(loc, locA, locB)
    | _ -> failwithf $"did not match {row}"

let calcBetween (a: int) b = (a + b) / 2

let part1 lines =
    let locationsMap = lines |> List.map parseRow |> Map.ofList

    let rec solveLocation map targetLoc =
        match Map.find targetLoc map with
        | IsAt(_, x, y) -> (x, y)
        | IsFrom(_, dx, dy, fromLoc) ->
            let (x, y) = solveLocation map fromLoc
            (x + dx, y + dy)
        | IsBetween(_, locA, locB) ->
            let (xA, yA) = solveLocation map locA
            let (xB, yB) = solveLocation map locB
            (calcBetween xA xB, calcBetween yA yB)

    solveLocation locationsMap "SHOVEL"

part1 input |> printfn "part1 : %A"

#r "nuget: Z3.Multiplatform"
#r "nuget: FsZ3"

open Microsoft.Z3
open Microsoft.Z3.Int
open Microsoft.Z3.Real
open Microsoft.Z3.Bool

let getVariables =
    function
    | IsAt(loc, _, _) -> [ loc ]
    | IsFrom(loc, _, _, fromLoc) -> [ loc; fromLoc ]
    | IsBetween(loc, locA, locB) -> [ loc; locA; locB ]

let instructions = input |> List.map (parseRow >> snd)

let xVar loc = $"{loc}_X"
let yVar loc = $"{loc}_Y"

let variables =
    instructions
    |> List.collect getVariables
    |> List.collect (fun v -> [ (xVar (v), Real(xVar (v))); (yVar (v), Real(yVar (v))) ])
    |> Map.ofList

let instructionToRule =
    function
    | IsAt(loc, x, y) -> [ variables[xVar (loc)] =. decimal x; variables[yVar (loc)] =. decimal y ]
    | IsFrom(loc, x, y, fromLoc) ->
        [
            variables[xVar (loc)] - variables[xVar (fromLoc)] =. decimal x
            variables[yVar (loc)] - variables[yVar (fromLoc)] =. decimal y
        ]
    | IsBetween(loc, locA, locB) ->
        [
            variables[xVar (loc)] + variables[xVar (loc)]
            - variables[xVar (locA)]
            - variables[xVar (locB)]
            =. 0m
            variables[yVar (loc)] + variables[yVar (loc)]
            - variables[yVar (locA)]
            - variables[yVar (locB)]
            =. 0m
        ]

let rules = instructions |> List.collect instructionToRule |> List.toArray

let result = Z3.Solve(rules)

match result with
| NoSolution -> printfn "No Solution"
| Unknown -> printfn "Unknown"
| Solution list ->
    let getSymbolValue symbolStr =
        list
        |> List.find (fun (x, _, _) -> x.ToString() = symbolStr)
        |> (fun (_, _, v) -> v.ToString())

    let x_x = getSymbolValue (xVar ("X"))

    let x_y = getSymbolValue (yVar ("Y"))

    printfn "part2 : (%s,%s)" x_x x_y
