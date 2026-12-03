module Dec03

open System.IO

let day = 3

let filename = MetaUtils.getTodayInput day

let inputStrings =
    File.ReadAllLines filename

let toArray (lines:string array) =
    lines
    |> Array.map _.ToCharArray()
    
let squaresDownRightFromMe (arr:char array array) (r0:int) (c0:int) =
    if arr[r0][c0] <> '#' then
        0
    else
        seq{
            for d = 1 to arr.Length-1 do
                let r = r0+d
                let c = c0+d
                if ArrayUtils.validPos arr (r,c) then
                    if arr[r][c] = '#' && arr[r0][c] = '#' && arr[r][c0] = '#' then
                        yield 1
        }
        |> Seq.sum
    
let allStraightSquares (arr:char array array) =
        seq{
            for r = 0 to arr.Length-1 do
                for c= 0 to arr[r].Length-1 do
                    yield squaresDownRightFromMe arr r c
        }
        |> Seq.sum

let squaresWithDiffFromMe(arr:char array array) (r0:int) (c0:int) =
    if arr[r0][c0] <> '#' then
        0
    else
        seq{
            //example: 3,1. 3 right, 1 down, then 1 left, 3 down, then 3 left, 1 up, (and 1 right, 3 up is back to start)
            for d1 = 1 to arr.Length-1 do
                for d2 = 0 to arr.Length-1 do
                let r1 = r0+d1
                let c1 = c0+d2
                let r2 = r1-d2
                let c2 = c1+d1
                let r3 = r2-d1
                let c3 = c2-d2
                if ArrayUtils.validPos arr (r1,c1) && arr[r1][c1] = '#'
                   && ArrayUtils.validPos arr (r2,c2) && arr[r2][c2] = '#'
                   && ArrayUtils.validPos arr (r3,c3) && arr[r3][c3] = '#' then
                        yield 1
        }
        |> Seq.sum

let allSquares (arr:char array array) =
        seq{
            for r = 0 to arr.Length-1 do
                for c= 0 to arr[r].Length-1 do
                    yield squaresWithDiffFromMe arr r c
        }
        |> Seq.sum
        
let count1 lines =
    lines
    |> toArray
    |> allStraightSquares

let calc1() =
    inputStrings
    |> count1
    |> printfn "Part1: %d"
    
let ex1 =
    [|
        "#.#"
        "..."
        "#.#"
    |]
    
let ex1_30 =
    [|
        "#####"
        "#####"
        "#####"
        "#####"
        "#####"
    |]
let calc1Ex() =
    ex1
    |> count1
    |> printfn "Ex1: %d"
let calc1Ex30() =
    ex1_30
    |> count1
    |> printfn "Ex1_30: %d"

let count2 lines =
    lines
    |> toArray
    |> allSquares

let calc2() =
    inputStrings
    |> count2
    |> printfn "Part2: %d"
    
let ex2 =
    [|
        "#.###"
        ".##.#"
        "##.##"
        ".#.#."
        ".##.#"
    |]

let calc2Ex() = 
    ex2
    |> count2
    |> printfn "Ex2: %d"