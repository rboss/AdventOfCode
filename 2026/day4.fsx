#load "../Utils.fsx"

open Utils
open System.Collections.Generic

let example = (AdventOfCode.fetchExample (2026, 4))

let input = (AdventOfCode.fetchInput (2026, 4))

let canPlace indexedList max =
    let rec verifyPos (acc: char array) list =
        match list with
        | [] -> true
        | (pos, c) :: rest ->
            let i = pos % max

            if acc[i] = '.' || acc[i] = c then
                acc[i] <- c
                verifyPos acc rest
            else
                false

    verifyPos (Array.init max (fun _ -> '.')) indexedList

let instructionsCount str =
    let indexedList = str |> Seq.indexed |> Seq.filter (snd >> (<>) '?') |> Seq.toList

    Seq.init 15 ((+) 1) |> Seq.filter (fun i -> canPlace indexedList i) |> Seq.head

instructionsCount "??b?????"
instructionsCount "??bg?v??"

let part1 lines =
    lines |> List.map instructionsCount |> List.sum

part1 input

let part2 lines =
    let posList =
        String.concat "" lines
        |> Seq.indexed
        |> Seq.filter (snd >> (<>) '?')
        |> Seq.groupBy snd
        |> Seq.map (fun (c, seq) -> Seq.map fst seq |> Seq.toList)
        |> Seq.toList

    let listsIntercepts hashsets =
        let rec intercepts (acc: HashSet<int>) sets =
            match sets with
            | [] -> false
            | set :: rest ->
                if acc.Overlaps set then
                    true
                else
                    acc.UnionWith(set)
                    intercepts acc rest

        intercepts (new HashSet<int>([])) hashsets

    Seq.init 20000 ((+) 1)
    |> Seq.filter (fun i ->
        posList
        |> List.map (List.map (fun x -> x % i) >> HashSet)
        |> listsIntercepts
        |> not)
    |> Seq.head

part2 input
