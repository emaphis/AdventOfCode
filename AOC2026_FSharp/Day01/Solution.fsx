// Day 01 - Advent of Code

#r "nuget: Unquote"

open System.IO
open Swensen.Unquote


/// Get data from the `..\data` directory and store it in a list of string
let getData (fileName: string) =
    File.ReadAllLines $"""{__SOURCE_DIRECTORY__}\..\Data\{fileName}"""
    |> List.ofSeq

/// Test data
let testData = getData "test01.txt"

/// Production data
let prodData = getData "data01.txt"


/// Parse example data to a list of ints
let parseExample (input: string list) =
    input   // .Split('\n')
    |> List.map (fun str -> str.Trim())
    |> List.map int

let tData = parseExample testData
//let pData = parseExample prodData

let processList lst =
    lst
    |> List.groupBy id
    |> List.map (fun (num, list) -> (num, list.Length))
    |> List.sortByDescending (fun list -> snd list)
    |> List.map fst

let prcList = processList tData
// [57; 76; 43; 78; 45; 55]


// Part 1

/// Sum a list of of strings representing integers
let part1 input =
    parseExample input
    |> processList
    |> List.take 3  // top 3
    |> List.reduce (*)    

//part1 testData // Answer: 186276
//part1 prodData // Answer: 71020800S


// Part 2

/// Sum a list of integers multiplied by 10
let part2 input =
    parseExample input
    |> processList
    |> List.rev
    |> List.take 3  // bottom 3
    |> List.reduce (*) 

//part2 testData // Answer: 193050
//part2 prodData // Answer: 31507434


// Tests and examples

let tData = parseExample testData
// [57; 57; 55; 57; 76; 78; 57; 45; 43; 78; 43; 76; 43; 78; 57; 45; 57; 76; 43;43; 76; 76]
let prcList = processList tData
// [57; 76; 43; 78; 45; 55]
part1 testData
// Answer: 186276

let tests () =
    printf "Testing.."
    test <@ parseExample testData = [57; 57; 55; 57; 76; 78; 57; 45; 43; 78; 43; 76; 43; 78; 57; 45; 57; 76; 43;43; 76; 76] @>
    test <@ processList tData = [57; 76; 43; 78; 45; 55] @>
    test <@ part1 testData = 186276 @>
    test <@ part2 testData = 193050 @>
    printfn "...done!"

do tests ()


// Output

let answers () =
    printfn $"Part 1: {part1 prodData}"
    printfn $"Part 2: {part2 prodData}"

do answers ()

// Part 1: 71020800
// Part 2: 31507434
