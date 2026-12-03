module Dec02

open System
open System.IO

let day = 2

let filename = MetaUtils.getTodayInput day

let inputStrings =
    File.ReadAllLines filename

let [<Literal>]field = "roygbv"

let howFarAndWhereIsNext (currentPos:int) (c:char) : (int * int)=
    let i = field.IndexOf c
    let dist =
        match i with
        | x when x < 0 -> failwith $"Invalid char %c{c}"
        | x when x <= currentPos -> x + field.Length - currentPos 
        | x -> x - currentPos
    dist, i    

let calcShort line =
    line
    |> Seq.fold (fun (acc, currentPos) c ->
        let dist, nextPos = howFarAndWhereIsNext currentPos c
        acc + dist, nextPos
        ) (0, 0)
    |> fst
        
let calcShortWithPrint part line =
    line
    |> calcShort
    |> printfn "%s %A" part

let calc (lines:string seq) part=
    lines
    |> Seq.head
    |> calcShortWithPrint part
    
let calcEx =
    "obbvb"
    |> calcShortWithPrint "Ex:"
    
let calc1 =
    calc inputStrings "Part1:"
    
let sortChars (s:string) =
    s
    |> Seq.groupBy id
    |> Seq.map (fun (c,arr) -> c, arr |> Seq.length)
    
let bestChar (available:seq<char*int>) (pos:int)=
    let best = 
        available
        |> Seq.map (fun (c,i) -> howFarAndWhereIsNext pos c |> fst, c, i)
        |> Seq.maxBy (fun (i,_,_) -> i)
        |> fun (_,c,i) -> c, i
    let rest = 
        available
        |> Seq.filter (fun (c,_) -> c <> fst best)
    best, rest

let rec loop (available:seq<char*int>) (pos:int) (dist:int) =
    match Seq.length available with
    | 0 -> dist, Seq.empty, pos  
    | _ ->
           let best, rest = bestChar available pos
           let bestString = Seq.replicate (snd best) (fst best)
           let nextDist, nextPos =
               bestString
               |> Seq.fold (fun (acc, currentPos) c ->
                   let dist, nextPos = howFarAndWhereIsNext currentPos c
                   acc + dist, nextPos
                   ) (dist, pos)
           loop rest nextPos nextDist
    
let calc2 =
    let sorted = 
        inputStrings
        |> Seq.head
        |> sortChars
    let dist, _, _ = loop sorted 0 0
    printfn "Part2: %d" dist

let calc2ex =
    let sorted = 
        "roygbvroygbvroygbv"
        |> sortChars
    let dist, _, _ = loop sorted 0 0
    printfn "Ex2: %d" dist
    
    
