// Day 01 - Advent of Code 2025

#r "nuget: Unquote"

open System.IO
open Swensen.Unquote



/// Parse each line into a tuple of direction and count of clicks
let parseLine (line: string) =
    let dir  =
        match line[0] with
        | 'L' -> 1
        | 'R' -> -1
        | _ -> failwith "bad line {line}" 
    let clicks = int (line[1..])
    dir, clicks

let parseFile input =
    input |> List.map parseLine


/// Get data from the `..\data` directory and parse it into a list of tuples
let getData (fileName: string) =
    File.ReadAllLines $"""{__SOURCE_DIRECTORY__}\..\Data\{fileName}"""
    |> List.ofSeq
    |> List.map (fun str -> str.Trim())
    |> parseFile 

/// Test data
let testData = getData "test01.txt"
/// Production data
//let prodData = getData "data01.txt"



// Part 1

// Modulo 100 function that wraps negative numbers to positive
let mod100 n =
    let res = n % 100
    if res < 0 then res + 100 else res

type Instr = {
    dir : int
    clicks : int
}

/// Dial state for Part 1
type DialPt1(pointer: int, hits: int) =
    member this.Rotate(instr: Instr) =
        let newPointer = mod100 (pointer + (instr.dir * instr.clicks))
        let newHits = hits + (if newPointer = 0 then 1 else 0)
        DialPt1(newPointer, newHits)





/// Starting point of count 
let start = 50

/// Sum a list of of strings representing integers
let part1 input =
    let data = getData input
    data
//    |> List.sum


part1 testData
// Answer: 150
//part1 prodData
// Answer: 510


// Part 2

/// Sum a list of integers multiplied by 10
let part2 input =
    let data = parseExample input
    data
  //  |> List.map (fun n -> n * 10)
  //  |> List.sum


part2 testData
// Answer:

//part2 prodData
// Answer:

// Tests and examples

let tests () =
    printf "Testing.."
    test <@ parseExample testData = [('L', 68); ('L', 30); ('R', 48); ('L', 5); ('R', 60); ('L', 55); ('L', 1);
   ('L', 99); ('R', 14); ('L', 82)] @> 
   // test <@ parseExample prodData =  [100; 101; 102; 103; 104] @>
    
    printfn "...done!"

do tests ()


// Output

let answers () =
    printfn $"Part 1: {part1 testData}"
//    printfn $"Part 2: {part2 prodData}"

do answers ()
