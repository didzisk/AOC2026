module Dec01

open System
open System.IO

let day = 1

let filename = MetaUtils.getTodayInput day

let inputStrings =
    File.ReadAllLines filename

let calc (lines:string seq) sortfun part=
    lines
    |> Seq.map (int64)
    |> Seq.groupBy id
    |> Array.ofSeq
    |> Array.map (fun (i,arr) -> i, arr |> Seq.length)
    |> sortfun
    |> Array.take 3
    |> Array.fold (fun acc (i,_) -> acc * i ) 1L
    |> printfn "%s %A" part
    
let calc1 (lines:string seq) =
    calc lines (Array.sortByDescending snd) "Part1:"
    
let calc2 (lines:string seq) =
    calc lines (Array.sortBy snd) "Part2:"
    
