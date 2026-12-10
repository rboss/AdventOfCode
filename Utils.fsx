module Utils

fsi.ShowDeclarationValues <- false

open System.Text.RegularExpressions

let expect expected actual =
    if expected = actual then
        printfn "Correct. %A" actual
    else
        printfn "Incorrect, got %A expected %A" actual expected

    actual

let tracePrint format a =
    printfn format a
    a

let parseInt (str: string) =
    match System.Int32.TryParse str with
    | true, v -> Ok v
    | false, _ -> Error [ str + " is not an integer" ]

let strToInt (str: string) = int str

let (|Integer|_|) (i: string) =
    match System.Int32.TryParse i with
    | true, v -> Some v
    | false, _ -> None

let (|Char|_|) (i: string) =
    match System.Char.TryParse i with
    | true, v -> Some v
    | false, _ -> None

let (|Regex|_|) pattern str =
    let m = Regex.Match(str, pattern)

    if m.Success then
        Some(List.tail [ for x in m.Groups -> x.Value ])
    else
        None

let rec allCombinations lst =
    match lst with
    | h :: rest -> List.allPairs [ h ] rest @ allCombinations rest
    | [] -> []

module Array2D =
    let tryGet (arr2d: 'a[,]) (y, x) =
        if (y >= 0 && x >= 0 && y < Array2D.length1 arr2d && x < Array2D.length2 arr2d) then
            Some arr2d[y, x]
        else
            None

    let getOrElse (arr2d: 'a[,]) (y, x) elseV =
        if (y >= 0 && x >= 0 && y < Array2D.length1 arr2d && x < Array2D.length2 arr2d) then
            arr2d[y, x]
        else
            elseV

    let flatten (arr2d: 'a[,]) = arr2d |> Seq.cast<'a> |> Seq.toArray


module AdventOfCode =

    let cacheF fn =
        let tmpPath = System.IO.Path.GetTempPath()

        fun args ->
            let cacheFile = hash (sprintf "%A" args) |> abs |> string

            let fullpath = System.IO.Path.Combine [| tmpPath; cacheFile |]

            match System.IO.File.Exists(fullpath) with
            | true -> System.IO.File.ReadAllLines(fullpath) |> Array.toList
            | false ->
                let result = fn args
                System.IO.File.WriteAllLines(fullpath, List.toArray result)
                result

    let _fetchInput (year, day) =
        let url = $"https://adventofcode.com/%i{year}/day/%i{day}/input"

        let client = new System.Net.Http.HttpClient()
        client.DefaultRequestHeaders.Add("Cookie", System.Environment.GetEnvironmentVariable("AOC_SESSION"))
        let str = client.GetStringAsync(url) |> Async.AwaitTask |> Async.RunSynchronously

        str.Split("\n", System.StringSplitOptions.RemoveEmptyEntries) |> Array.toList

    let _fetchExample (year, day) =
        let url = $"https://adventofcode.com/%i{year}/day/%i{day}"

        let client = new System.Net.Http.HttpClient()
        client.DefaultRequestHeaders.Add("Cookie", System.Environment.GetEnvironmentVariable("AOC_SESSION"))
        let str = client.GetStringAsync(url) |> Async.AwaitTask |> Async.RunSynchronously

        let regex = Regex("<pre><code>(.*?)</code></pre>", RegexOptions.Singleline)

        let m = regex.Match(str)

        if m.Success then
            m.Groups[1].Value.Split("\n", System.StringSplitOptions.RemoveEmptyEntries)
            |> Array.toList
            |> List.filter (fun s -> s <> "")
        else
            failwith "No example input found"

    let fetchInput = _fetchInput
    let fetchExample = _fetchExample
