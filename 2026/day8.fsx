#load "../Utils.fsx"

open Utils

let rec unfoldUntil (minStrLength: int) (str: string) =
    let builder = new System.Text.StringBuilder(str, 2 * minStrLength)

    let mutable n = 1

    while (builder.Length < minStrLength) do
        builder.Append(builder.ToString().Substring(n - 1, n) |> Seq.rev |> Seq.toArray)
        |> ignore

        n <- n + 1

    builder.ToString()

let rec findSubstring start length (str: string) =
    let result = unfoldUntil (start + length) str
    result.ToString().Substring(start - 1, length)

let inline nSum n = (1L + n) * n / 2L

let part1 start length str = findSubstring start length str

part1 1349 16 "grbnkwpq" |> expect "krbknbpwkngqpwkr"

let iterationsUntil baseOffset minValue =
    Seq.initInfinite int64
    |> Seq.map (fun i -> i, nSum i)
    |> Seq.map (fun (i, v) -> (i, v + baseOffset))
    |> Seq.skipWhile (snd >> (>=) minValue)
    |> (Seq.head >> fst)

let findPreviousIndex basePadding passwordLength index =
    let iterations = iterationsUntil basePadding index

    let offsetSubstring = index - (basePadding + nSum (iterations - 1L))

    iterations + (iterations - offsetSubstring - (passwordLength - 1L))

let rec iterateOffsets initialStr passwordLength targetOffset =
    let baseOffset = String.length initialStr |> int64

    let rec next offsetIndex =
        let previousIndex = findPreviousIndex baseOffset (int64 passwordLength) offsetIndex

        if (previousIndex > 1000L) then
            next previousIndex |> Seq.rev
        else
            findSubstring (int previousIndex) passwordLength initialStr |> Seq.rev

    next targetOffset |> Seq.toArray |> System.String

iterateOffsets "abcde" 8 100000000000060L

iterateOffsets "grbnkwpq" 16 100000000001349L |> expect "bgqkwkrbgqpwnkrb"
