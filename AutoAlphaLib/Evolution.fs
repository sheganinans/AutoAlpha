module AutoAlphaLib.Evolution

open System

open System.IO
open AutoAlphaLib.Ast
open FSharp.Collections.ParallelSeq

open Smoosh.Encoder
open Smoosh.Decoder

//let refs = data |> Seq.head |> _.Value |> Seq.head |> _.Value |> Map.keys |> Array.ofSeq

open FileInputOps

type Ctx =
  {
    Run  : DateTime
    Id   : Guid
    Gen  : int
    Data : TickerData
    Refs : string []
    Pop  : Ast []
  }

let filterNegNeg (ast : Ast.Ast) : bool =
  match ast with
  | Unary f ->
    match f.Fn with
    | Neg ->
      match f.A with
      | Unary f ->
        match f.Fn with
        | Neg -> false
        | _ -> true
      | _ -> true
    | _ -> true
  | _ -> true
  
let filterSubSame (ast : Ast.Ast) : bool =
  match ast with
  | Binary f ->
    match f.Fn with
    | Sub -> f.A <> f.B
    | _ -> true
  | _ -> true

let rec combinations n =
  let numbers = [|1..n|]
  let rec go n =
    match n with
    | 0 -> seq {[]}
    | n ->
      seq {
        for combo in go (n - 1) do
          for num in numbers do
            yield num :: combo
      }
  go n
  
let toCorr (a : float32 []) (b : float32 []) : float32 =
  let a, b = Array.zip a b |> Array.skipWhile (fun (a,b) -> Single.IsNaN a || Single.IsNaN b) |> Array.unzip
  if a.Length = 0 then nanf else ArraySegmentUtils.pearsons (ArraySegment a) (ArraySegment b)

let modeWithTolerance (tolerance: float) (arr: float32 []) =
  let bucketKey value = Math.Round (value / tolerance)
  let buckets = System.Collections.Generic.Dictionary<_, int>()
  arr |> Array.iter (fun value ->
    let key = bucketKey (float value)
    if key <> 0. then
      if buckets.ContainsKey key
      then buckets[key] <- buckets[key] + 1
      else buckets.Add (key, 1))
  let maxCount = buckets.Values |> Seq.max
  let modes = buckets |> Seq.filter (fun kv -> kv.Value = maxCount) |> Seq.map (fun kv -> kv.Key * tolerance)
  Seq.toArray modes |> Array.average |> float32
  
let printUpperTriangular (ns : float32 [] []) =
  for i, ex in ns |> Array.zip [|0..ns.Length-1|] do
    for _ in 0..i do printf "     "
    for n in ex do printf $"%0.2f{n} "
    printfn ""
    
let filterCandidate (upperTri : float32 [] []) (n : int) =
  [|
    let l = upperTri.Length
    for i, ex in upperTri |> Array.zip [|0..l-1|] do
      if i <> n then ex |> Array.mapi (fun j x -> if i + (j+1) = n then None else Some x) |> Array.choose id
  |]

let projCandidate (upperTri : float32 [] []) (n : int) =
  [|
    let l = upperTri.Length
    for i, ex in upperTri |> Array.zip [|0..l-1|] do
      if i = n then ex else ex |> Array.mapi (fun j x -> if i + (j+1) = n then Some x else None) |> Array.choose id
  |] |> Array.collect id

let toCorrAt (upperTri : float32 [] []) (a : int) (b : int) : float32 =
  if a = b then 1f else if a < b then upperTri[a][b - a - 1] else upperTri[b][a - b - 1]

let upperTriToFull (upperTri : float32 [] []) : float32 [] [] =
  [|
    for i in [|0..upperTri.Length-1|] do [| for j in [|0..upperTri.Length-1|] do toCorrAt upperTri i j |]      
  |]

type Elite =
  {
    Ast     : Ast.Ast
    Horizon : int
    Mode    : float32
  }

let genUpperTri (data : TickerData) (pop : Ast.Ast []) : float32 [] [] =
  printfn $"{pop.Length}"
  let data =
    data |> Seq.map (fun kv ->
      let ticker = kv.Key
      let data = kv.Value
      let SPLIT = 0.8
      let TAKE = int (SPLIT * float data.Count)
      let trainDates = data |> Map.keys |> Seq.sort |> Seq.skip TAKE |> Seq.toArray
      let trainData = trainDates |> Array.map (fun d -> d, data[d]) |> Map.ofArray
      {| Ticker = ticker; Refs = trainData |}) |> Array.ofSeq
  let ssas = pop |> Array.map SSAEval.compile
  let start = DateTime.Now
  let m =
    ssas |> Array.zip [|0..ssas.Length-1|] |> Array.map (fun (i, a) ->
      if i = 0 then printfn $"%04i{i}: %0.3f{(float i / float ssas.Length)*100.}%%"
      else
        let perc = 100. * (float i / float pop.Length)
        let timeLeftEstimate = (DateTime.Now - start) * ((100. - perc) / perc)
        printfn $"%04i{i}: %0.3f{(float i / float ssas.Length)*100.}%%, est time left: {timeLeftEstimate/2.}"
      i, data |> PSeq.map (fun data ->
        data.Ticker, [|
          for kv in data.Refs do
            let len = kv.Value |> Seq.head |> _.Value.Length
            kv.Key, SSAEval.eval len {Refs = kv.Value} a
        |] |> Map.ofArray) |> Map.ofSeq) |> Map.ofSeq
  let data = data |> Array.map (fun d -> {| Ticker = d.Ticker; Dates = d.Refs.Keys |> Array.ofSeq |})
  let start = DateTime.Now
  [|0..ssas.Length-1|] |> Array.map (fun i ->
    if i = 0 then printfn $"%04i{i}: %0.3f{(float i / float ssas.Length)*100.}%%"
    else
      let perc = 100. * (float i / float pop.Length)
      let timeLeftEstimate = (DateTime.Now - start) * ((100. - perc) / perc)
      printfn $"%04i{i}: %0.3f{(float i / float ssas.Length)*100.}%%, est time left: {timeLeftEstimate/2.}"
    let mA = m[i]
    [|i+1..ssas.Length-1|] |> Array.map (fun j ->
      let mB = m[j]
      data |> PSeq.collect (fun data ->
        let mA, mB = mA[data.Ticker], mB[data.Ticker]
        data.Dates |> Array.map (fun d -> toCorr mA[d] mB[d]))
      |> Seq.toArray
      |> modeWithTolerance 0.001))

//   File.WriteAllBytes ("./upperTri.smoosh", mkEncoder<float32 [] []> () avgs |> Array.ofSeq)


let eliteDec = mkDecoder<Elite []> ()
let fullInfo = File.ReadAllBytes "/home/jinn/src/AutoAlpha/AutoAlpha/2nd_elite.smoosh" |> eliteDec
let fullInfoFor58 = fullInfo |> Array.filter (fun x -> x.Horizon = 58)
let m = fullInfoFor58 |> Array.map (fun i -> i.Ast, i.Mode) |> Map.ofArray
let elite = fullInfoFor58 |> Array.sortByDescending _.Mode |> Array.map _.Ast
let data = readData ()

let eliminateFeatures (elite : Ast []) =
  let mutable minsAcc = []
  let mutable maxsAcc = []
  let mutable avgsAcc = []
  let mutable elite = elite
  printfn $"{elite.Length}"
  let mutable upperTri = genUpperTri data elite
  printfn $"{upperTri.Length}"
  let mutable breaker = false
  while not breaker do
    let res =
      [|0..upperTri.Length-1|] |> PSeq.map (fun i ->
        let res = projCandidate upperTri i |> Array.map (fun n -> if Single.IsNaN n || Single.IsInfinity n then 1f else n)
        i,
        if res.Length = 0 then 1f else
          res
          |> Array.sortDescending
          |> Array.truncate (int (sqrt (float elite.Length)))
          |> Array.average
          |> fun a ->
            let ind = elite[i]
            let avg = m[ind]
            let avg = if Single.IsNaN avg || Single.IsInfinity avg then 0f else avg
            [|a; 1f - avg; 1f - (1f / float32 ind.Size)|] |> Array.average)
      |> PSeq.sortBy snd
      |> Array.ofSeq
      |> Array.rev
    let avgs = res |> Array.map snd
    minsAcc <- (avgs |> Array.min) :: minsAcc
    maxsAcc <- (avgs |> Array.max) :: maxsAcc
    avgsAcc <- (avgs |> Array.average) :: avgsAcc
    printfn $"{elite.Length}: {avgs |> Array.average}, {avgs |> Array.min}, {avgs |> Array.max}"
    let res = res |> Array.truncate 5
    res |> Array.iter (fun (i, avg) ->
      printfn $"%03i{i}: %0.3f{avg}"
      printfn $"{elite[i]}")
    let i, avg = res |> Array.head
    printfn $"removing {i}, {elite[i]}"
    printfn ""
    if avg > 0.7f then
      upperTri <- filterCandidate upperTri i
      elite <- elite |> Array.mapi (fun j x -> if i = j then None else Some x) |> Array.choose id
    else breaker <- true
  {| Elite = elite; UpperTri = upperTri |}

let trainData =
  data |> Seq.map (fun kv ->
    let ticker = kv.Key
    let data = kv.Value
    let SPLIT = 0.8
    let TAKE = int (SPLIT * float data.Count)
    let trainDates = data |> Map.keys |> Seq.sort |> Seq.take TAKE |> Seq.toArray
    let trainRets = returnsByHorizon |> Array.find (fun (t, _) -> t = ticker) |> snd
    let trainData = trainDates |> Array.map (fun d -> d, data[d]) |> Map.ofArray
    {| Ticker = ticker; Rets = trainRets; Refs = trainData |})

let private step (ctx : Ctx) =
  let pop = ctx.Pop
  let start = DateTime.Now
  let mutable acc = []
  pop |> Seq.iteri (fun i prog ->
    if i <> 0 then
      let perc = 100. * (float i / float pop.Length)
      let timeLeftEstimate = (DateTime.Now - start) * ((100. - perc) / perc)
      do printfn $"{timeLeftEstimate}: {prog}"
    let ssa = SSAEval.compile prog
    let res =
      trainData |> PSeq.collect (fun kv ->
        let trainRets = kv.Rets
        let refsByDay = kv.Refs
        refsByDay |> Seq.map (fun kv ->
          let refs = kv.Value
          let len = refs |> Seq.head |> _.Value.Length
          let res = SSAEval.eval len {Refs = refs} ssa
          let trainRets = trainRets[kv.Key]
          {|
            Corrs = NextGen._horizons |> Array.map (fun h ->
              let hs = trainRets[h]
              h, toCorr (res |> Array.take hs.Length) hs) |> Map.ofArray
          |})) |> Array.ofSeq
    NextGen._horizons |> Array.iter (fun h ->
      let res = res |> Array.map (_.Corrs[h])
      let mode = res |> modeWithTolerance 0.001
      if mode > 0.25f && mode <= 1f then
        let fileName = $"{mode}-{h}-{prog}"
        printfn $"writing {fileName}!"
        acc <- { Ast = prog; Horizon = h; Mode = mode } :: acc))
  let eliteEnc = mkEncoder<Elite []> ()
  File.WriteAllBytes ($"./%03i{ctx.Gen}_elite.smoosh", acc |> Array.ofList |> eliteEnc |> Array.ofSeq)
  
