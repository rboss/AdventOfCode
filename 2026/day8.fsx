#load "../Utils.fsx"

open Utils

let rec unfoldUntil (minStrLength: int) (str: string) =
    let arr = Array.zeroCreate (minStrLength * 2)
    str.CopyTo(0, arr, 0, str.Length)
    let mutable currentLength = str.Length
    let mutable n = 1

    while (currentLength < minStrLength) do
        arr[n - 1 .. (n + n - 2)]
        |> Array.rev
        |> fun a -> a.CopyTo(arr, (currentLength))

        currentLength <- currentLength + n
        n <- n + 1

    arr[0 .. currentLength - 1] |> System.String

let rec findSubstring start length (str: string) =
    let result = unfoldUntil (start + length) str
    result.ToString().Substring(start - 1, length)

let part1 start length str = findSubstring start length str

part1 1349 16 "grbnkwpq" |> expect "krbknbpwkngqpwkr"

let inline nSum n = (1L + n) * n / 2L

let iterationsUntil baseOffset minValue =
    let rec iterate value n =
        if value < minValue then
            iterate (value + n + 1L) (n + 1L)
        else
            n

    iterate baseOffset 0L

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

let part2 start length str = iterateOffsets start length str

part2 "abcde" 8 100000000000060L

part2 "grbnkwpq" 16 100000000001349L |> expect "bgqkwkrbgqpwnkrb"
