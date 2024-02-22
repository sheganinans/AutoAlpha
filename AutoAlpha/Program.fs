open System
open System.IO
open AutoAlphaLib
open AutoAlphaLib.Evolution
open AutoAlphaLib.SSAEval
open FSharp.Collections.ParallelSeq
open Plotly.NET
open Smoosh.Encoder
open Smoosh.Decoder

let readData () =
  let dec = mkDecoder<TickerData> ()
  File.ReadAllBytes "/home/jinn/src/AutoAlpha/AutoAlpha/data.smoosh" |> dec
  
let saveData (data : TickerData) =
  let enc = mkEncoder<TickerData> ()
  File.WriteAllBytes ("./data.smoosh", (enc data |> Array.ofSeq))

type Data =
  {
    Date : DateTime
    Refs : Refs
  }

type TrainTestSplit =
  {
    Ticker : string
    Train : Data []
    Test  : Data []
  }
  
type ReturnByHorizon =
  {
    Horizon : int
    Ticker : string
    Train : Map<DateTime, float32 []>
    Test  : Map<DateTime, float32 []>
  }

type EvalRes =  
  {
    Ast: Ast.Ast
    Date: DateTime
    Ticker: string
    Corrs: Map<int,float32>
  }

let trainTestSplit (data : TickerData) : TrainTestSplit pseq =
  data |> PSeq.map (fun kv ->
    let ticker = kv.Key
    let data = kv.Value
    if not (Directory.Exists $"./charts/{ticker}") then Directory.CreateDirectory $"./charts/{ticker}" |> ignore
    let SPLIT_PERC = 0.8
    let SPLIT = int (SPLIT_PERC * float data.Count)
    let trainDates = data |> Map.keys |> Seq.sort |> Seq.take SPLIT |> Seq.toArray
    let testDates  = data |> Map.keys |> Seq.sort |> Seq.skip SPLIT |> Seq.toArray
    let trainData = trainDates |> Array.map (fun d -> d, data[d])
    let testData  =  testDates |> Array.map (fun d -> d, data[d])
    {
      Ticker = ticker
      Train = trainData |> Array.map (fun (date, refs) -> { Date = date; Refs = refs })
      Test  =  testData |> Array.map (fun (date, refs) -> { Date = date; Refs = refs })
    })

let toHorizon (horizon : int) (refs : Refs) : float32 [] =
  refs["AvgPrices"]
  |> Array.windowed horizon
  |> Array.map (fun r -> (r[horizon-1] - r[0]) / r[0])

let toCorr (a : float32 []) (b : float32 []) : float32 =
  let a, b = Array.zip a b |> Array.skipWhile (fun (a,b) -> Single.IsNaN a || Single.IsNaN b) |> Array.unzip
  if a.Length = 0 then nanf else ArraySegmentUtils.pearsons (ArraySegment a) (ArraySegment b)

let toRefs (data: TickerData) : string [] =
  data |> Seq.head |> _.Value |> Seq.head |> _.Value |> Map.keys |> Array.ofSeq

let retsByHorizon (horizons : int []) (trainTestSplit : TrainTestSplit []) =
  horizons |> PSeq.collect (fun h ->
    trainTestSplit |> Array.map (fun tts ->
      (tts.Ticker, h),
      {
        Ticker = tts.Ticker
        Horizon = h 
        Train = tts.Train |> Array.map (fun d -> d.Date, toHorizon h d.Refs) |> Map.ofArray
        Test  = tts.Test  |> Array.map (fun d -> d.Date, toHorizon h d.Refs) |> Map.ofArray
      }))
  |> Map.ofSeq

// let train () =
//   let data = readData ()
//   let refs = toRefs data
//   let pop = NextGen.genLevel1 refs
//   let trainTestSplit = trainTestSplit data |> Array.ofSeq
//   let horizons = NextGen._horizons
//   let rets = retsByHorizon horizons trainTestSplit
//   let dataByTicker = trainTestSplit |> Array.groupBy _.Ticker |> Map.ofArray
//   let ssas = pop |> Array.mapi (fun i c -> i, SSAEval.compile c)
//
//   dataByTicker |> PSeq.collect (fun kv ->
//     let ticker, trainTestSplits = kv.Key, kv.Value
//     printfn $"eval: {ticker}"
//     ssas |> Array.collect (fun (i, ssa) ->
//       trainTestSplits |> Array.collect (fun tts ->
//         tts.Train |> Array.map (fun data ->
//           let len = data |> _.Refs |> Seq.head |> _.Value.Length
//           let res = SSAEval.eval len {Refs = data.Refs} ssa
//           {
//             Ticker = tts.Ticker
//             Date = data.Date
//             Ast = pop[i]
//             Corrs =
//               horizons
//               |> Array.map (fun h -> h, toCorr res rets[tts.Ticker, h].Train[data.Date])
//               |> Map.ofArray
//           }))))

type EvalResMap = Map<string * DateTime, EvalRes>

let train_old () =
  let data = readData ()
  let refs = data |> Seq.head |> _.Value |> Seq.head |> _.Value |> Map.keys |> Array.ofSeq
  let pop = NextGen.genLevel1 refs
  let enc = mkEncoder<EvalRes [] []> ()

  let prog = SSASetEval.compile pop
  // let m = (prog |> Array.map fst |> Array.max) + 1
  // let r = (prog |> Array.map fst |> Array.filter (fun x -> x < 0) |> Array.map abs |> Array.max)
  // printfn $"l: {prog.Length}, m: {m}, r: {r}"
  //
  // File.WriteAllText ("./prog.txt", $"""{prog |> Array.map (fun (a, b) -> $"{a} <- {b}") |> String.concat "\n"}""")
  // printfn "start!"
  //
  data |> PSeq.iter (fun kv ->
    let ticker = kv.Key
    let data = kv.Value
    if not (Directory.Exists $"./charts/{ticker}") then Directory.CreateDirectory $"./charts/{ticker}" |> ignore
    let SPLIT = 0.8
    let TAKE = int (SPLIT * float data.Count)
    let trainDates = data |> Map.keys |> Seq.sort |> Seq.take TAKE |> Seq.toArray
    //let testDates  = data |> Map.keys |> Seq.sort |> Seq.skip TAKE |> Seq.toArray
    let trainData = trainDates |> Array.map (fun d -> d, data[d])
    //let testData = testDates |> Array.map (fun d -> d, data[d])
    let retHorizons = NextGen._horizons
    let trainRets =
      trainData |> Array.map (fun (d, data) ->
        let prices = data["AvgPrices"]
        d,
        (retHorizons |> Array.map (fun h ->
          h, prices |> Array.windowed h |> Array.map (fun r -> (r[h-1] - r[0]) / r[0])))
        |> Map.ofArray) |> Map.ofArray
    printfn $"eval: {ticker}"
    let res =
      trainData |> Array.map (fun d ->
        let date, data = d
        let res = SSASetEval.eval (data |> Seq.head |> _.Value.Length) {Refs = data} prog
        res |> Array.mapi (fun i r ->
          {
            Ticker = ticker
            Date = date
            Ast = pop[i]
            Corrs = retHorizons |> Array.map (fun h ->
              let hs = trainRets[date].[h]
              h, toCorr (r |> Array.take hs.Length) hs) |> Map.ofArray
          }))
    File.WriteAllBytes ($"./train_eval_res/{ticker}.smoosh", enc res |> Array.ofSeq))

//train_old ()

type EvalResAvgs =
  { Key : Ast.Ast * int; Value: float32 []; Avg : float32 }

let eval_stats () =
  let dec = mkDecoder<EvalRes [] []> ()
  let res =
    Directory.EnumerateFiles "./train_eval_res"
    |> PSeq.collect (fun file ->
      printfn $"{file}"
      let res = File.ReadAllBytes file |> dec
      [|
        for expr in res do
          let corrs = expr |> Array.map _.Corrs
          for h in NextGen._horizons do
            yield (expr[0].Ast, h), corrs |> Array.map (fun c -> c[h]) |> Array.filter (fun n -> not (Single.IsNaN n || Single.IsInfinity n))
      |])
    |> PSeq.groupBy fst
    |> PSeq.map (fun (k, vs) ->
      let vs = vs |> Seq.map snd |> Array.ofSeq |> Array.collect id
      if vs.Length < 100 then None else Some { Key = k; Value = vs; Avg = vs |> Array.average })
    |> PSeq.choose id
    |> PSeq.filter (fun x -> abs x.Avg > 0.1f)
    |> Array.ofSeq
  
  // res
  // |> PSeq.groupBy (_.Key >> snd)
  // |> PSeq.map (fun (k, v) -> k, v |> Seq.map (_.Avg >> abs) |> Seq.average)
  // |> Seq.sortByDescending snd
  // |> Seq.iter (fun (k, v) -> printfn $"{k}: {v}")
  
  let encAst = mkEncoder<EvalResAvgs []> ()
  File.WriteAllBytes ("./train_eval_res.smoosh", encAst res |> Array.ofSeq)
  
  // res
  // |> PSeq.iter (fun x ->
  //   let ast, i = x.Key
  //   Chart.Histogram x.Value
  //   |> Chart.withTitle $"{i}s"
  //   |> Chart.saveHtml $"./train_charts/%0.5f{x.Avg}-{i}-{ast}.html")

//eval_stats ()

let vizEvalRes () =
  let dec = mkDecoder<EvalResAvgs []> ()
  let res = File.ReadAllBytes "./train_eval_res.smoosh" |> dec |> Array.sortByDescending _.Avg
  let data = readData()["AAPL"] |> Map.toArray |> Array.sortByDescending fst
  let TAKE = float data.Length * 0.8 |> int
  let train = data |> Array.take TAKE
  for day, ctx in train do
    if not (Directory.Exists $"./aapl_charts_gen1/%04i{day.Year}-%02i{day.Month}-%02i{day.Day}")
    then Directory.CreateDirectory $"./aapl_charts_gen1/%04i{day.Year}-%02i{day.Month}-%02i{day.Day}" |> ignore
    let eval = eval ctx["AvgPrices"].Length {Refs = ctx}
    let trainRets =
      data |> Array.map (fun (d, data) ->
        let prices = data["AvgPrices"]
        d,
        (NextGen._horizons |> Array.map (fun h ->
          h, prices |> Array.windowed h |> Array.map (fun r -> (r[h-1] - r[0]) / r[0])))
        |> Map.ofArray) |> Map.ofArray
    for res in res do
      let price = ctx["AvgPrices"]
      let retAtHorizon = trainRets[day].[snd res.Key]
      let eval_res = eval (res |> (_.Key >> fst >> compile))        
      [ Chart.Line ([|1..price.Length|], price, Name="price")
        Chart.Line ([|1..retAtHorizon.Length|], retAtHorizon, Name= $"ret {snd res.Key}")
        Chart.Line ([|1..eval_res.Length|], eval_res, Name= $"%0.4f{res.Avg} {snd res.Key} {fst res.Key}")
      ]
      |> Chart.SingleStack (Pattern = StyleParam.LayoutGridPattern.Coupled)
      |> Chart.saveHtml $"./aapl_charts_gen1/%04i{day.Year}-%02i{day.Month}-%02i{day.Day}/%0.4f{res.Avg}-{snd res.Key}-{fst res.Key}.html"

//vizEvalRes ()

type Elite =
  {
    Ast     : Ast.Ast
    Horizon : int
    Avg     : float32
  }
  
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

let nextGen2 (prevPop : Ast.Ast Set) =
  let data = readData ()
  let prevPop = prevPop |> Set.toArray
  let pop = prevPop |> NextGen.nextGen |> Set.ofSeq |> Set.toArray
  printfn $"{pop.Length}"
  let returnsByHorizon =
    data |> PSeq.map (fun kv ->
      let ticker = kv.Key
      let data = kv.Value
      let SPLIT = 0.8
      let TAKE = int (SPLIT * float data.Count)
      let trainDates = data |> Map.keys |> Seq.sort |> Seq.take TAKE |> Seq.toArray
      let trainData = trainDates |> Array.map (fun d -> d, data[d])
      ( ticker
      , trainData |> Array.map (fun (d, data) ->
          let prices = data["AvgPrices"]
          d,
          (NextGen._horizons |> Array.map (fun h ->
            h, prices |> Array.windowed h |> Array.map (fun r -> (r[h-1] - r[0]) / r[0])))
          |> Map.ofArray) |> Map.ofArray
      ))
      |> Seq.toArray
  let data =
    data |> Seq.map (fun kv ->
      let ticker = kv.Key
      let data = kv.Value
      let SPLIT = 0.8
      let TAKE = int (SPLIT * float data.Count)
      let trainDates = data |> Map.keys |> Seq.sort |> Seq.take TAKE |> Seq.toArray
      let trainRets = returnsByHorizon |> Array.find (fun (t, _) -> t = ticker) |> snd
      let trainData = trainDates |> Array.map (fun d -> d, data[d]) |> Map.ofArray
      {| Ticker = ticker; Rets = trainRets; Refs = trainData |})
  printfn $"returnsByHorizon: {returnsByHorizon.Length}"
  let start = DateTime.Now
  let mutable acc = []
  pop |> Seq.iteri (fun i prog ->
    if i <> 0 then
      let perc = 100. * (float i / float pop.Length)
      let timeLeftEstimate = (DateTime.Now - start) * ((100. - perc) / perc)
      do printfn $"{timeLeftEstimate}: {prog}"
    let ssa = compile prog
    let res =
      data |> PSeq.collect (fun kv ->
        let trainRets = kv.Rets
        let refsByDay = kv.Refs
        refsByDay |> Seq.map (fun kv ->
          let refs = kv.Value
          let len = refs |> Seq.head |> _.Value.Length
          let res = eval len {Refs = refs} ssa
          let trainRets = trainRets[kv.Key]
          {|
            Corrs = NextGen._horizons |> Array.map (fun h ->
              let hs = trainRets[h]
              h, toCorr (res |> Array.take hs.Length) hs) |> Map.ofArray
          |})) |> Array.ofSeq
    NextGen._horizons |> Array.iter (fun h ->
      let res = res |> Array.map (_.Corrs[h])
      let avg = res |> modeWithTolerance 0.1
      if avg > 0.25f && avg <= 1f then
        acc <- { Ast = prog; Horizon = h; Avg = avg } :: acc
        let fileName = $"./2nd_charts/{avg}-{h}-{prog}.html"
        printfn $"writing {fileName}!"
        Chart.Histogram res
        |> Chart.withTitle $"{prog}"
        |> Chart.saveHtml fileName))
  let eliteEnc = mkEncoder<Elite []> ()
  File.WriteAllBytes ("./2nd_elite.smoosh", acc |> Array.ofList |> eliteEnc |> Array.ofSeq)  


let dec = mkDecoder<EvalResAvgs []> ()
let res = File.ReadAllBytes "/home/jinn/src/AutoAlpha/AutoAlpha/train_eval_res.smoosh" |> dec |> Array.filter (fun x -> x.Avg > 0.25f)
let uniqPop = res |> Array.map (_.Key >> fst) |> Set.ofArray
nextGen2 uniqPop

let countGen2 () =
  let files =
    Directory.EnumerateFiles "./2nd_charts"
    |> Seq.filter (fun f -> f.EndsWith ".html")
    |> Seq.map (fun f ->
      let splitPath = f.Split '/'
      let name = splitPath[splitPath.Length - 1]
      let splitName = name.Split '-'
      let avg = single splitName[0]
      let horizon = int splitName[1]
      {| Avg = avg; Horizon = horizon |})
    |> Seq.groupBy _.Horizon
    |> Seq.map (fun (k, v) -> k, v |> Seq.toArray |> Array.sortByDescending _.Avg)
  [
    for h, v in files |> Seq.sortByDescending fst do
      Chart.Line ([1..v.Length], v |> Array.map _.Avg, Name= $"%02i{h}")
  ]
  |> Chart.combine
  |> Chart.saveHtml "curves.html"


//countGen2 ()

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

let example = [|
  [|  1f;2f;3f;4f|]
  [|     5f;6f;7f|]
  [|        8f;9f|]
  [|           10f|]
  [|              |]
|]

let toCorrAt (upperTri : float32 [] []) (a : int) (b : int) : float32 =
  if a = b then 1f else if a < b then upperTri[a][b - a - 1] else upperTri[b][a - b - 1]

let upperTriToFull (upperTri : float32 [] []) : float32 [] [] =
  [|
    for i in [|0..upperTri.Length-1|] do
      [| for j in [|0..upperTri.Length-1|] do toCorrAt upperTri i j |]      
  |]

[|0..example.Length-1|] |> Array.iter (fun i ->
  let p = projCandidate example i
  p |> Array.iter (printf "%0.3f ")
  printfn "")
printfn ""
example |> upperTriToFull |> Array.iter (fun row -> row |> Array.iter (printf "%0.3f "); printfn "")


let remHighestCorr (upperTri : float32 [] []) : float32 [] [] =
  let mutable upperTri = upperTri
  let mutable breaker = false
  while not breaker do
    let i, _ =
      [|0..upperTri.Length-1|]
      |> Array.map (fun i -> i, projCandidate upperTri i |> Array.average)
      |> Array.sortByDescending snd
      |> Array.head
    printUpperTriangular upperTri
    upperTri <- filterCandidate upperTri i
    let avgCorr =
      [|0..upperTri.Length-1|]
      |> Array.map (fun i -> projCandidate upperTri i |> Array.average)
      |> Array.average    
    if avgCorr < 0.85f then breaker <- true
  upperTri
  
let genUpperTri (pop : Ast.Ast []) =
  let data = readData ()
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
  let ssas = pop |> Array.map compile
  let avgs =
    let start = DateTime.Now
    let m =
      ssas |> Array.zip [|0..ssas.Length-1|] |> Array.map (fun (i, a) ->
        if i = 0 then printfn $"%04i{i}: %0.3f{(float i/ float ssas.Length)*100.}%%"
        else
          let perc = 100. * (float i / float pop.Length)
          let timeLeftEstimate = (DateTime.Now - start) * ((100. - perc) / perc)
          printfn $"%04i{i}: %0.3f{(float i/ float ssas.Length)*100.}%%, est time left: {timeLeftEstimate/2.}"
        i, data |> PSeq.map (fun data ->
          data.Ticker, [|
            for kv in data.Refs do
              let len = kv.Value |> Seq.head |> _.Value.Length
              kv.Key, eval len {Refs = kv.Value} a
          |] |> Map.ofArray) |> Map.ofSeq) |> Map.ofSeq
    let data = data |> Array.map (fun d -> {| Ticker = d.Ticker; Dates = d.Refs.Keys |> Array.ofSeq |})
    let start = DateTime.Now
    [|0..ssas.Length-1|] |> Array.map (fun i ->
      if i = 0 then printfn $"%04i{i}: %0.3f{(float i/ float ssas.Length)*100.}%%"
      else
        let perc = 100. * (float i / float pop.Length)
        let timeLeftEstimate = (DateTime.Now - start) * ((100. - perc) / perc)
        printfn $"%04i{i}: %0.3f{(float (i-1)/ float ssas.Length)*100.}%%, est time left: {timeLeftEstimate/2.}"
      let mA = m[i]
      [|i+1..ssas.Length-1|] |> Array.map (fun j ->
        let mB = m[j]
        data |> PSeq.map (fun data ->
          let mA, mB = mA[data.Ticker], mB[data.Ticker]
          data.Dates |> Array.map (fun d -> toCorr mA[d] mB[d]) |> Array.average)
        |> PSeq.average))
  File.WriteAllBytes ("./upperTri.smoosh", mkEncoder<float32 [] []> () avgs |> Array.ofSeq)

let eliteDec = mkDecoder<Elite []> ()
let fullInfo = File.ReadAllBytes "/home/jinn/src/AutoAlpha/AutoAlpha/2nd_elite.smoosh" |> eliteDec
let fullInfoWAvgs =
  fullInfo
  |> Array.groupBy _.Ast
  |> Array.map (fun (k, v) -> {| Ast = k; Avg = v |> Array.map _.Avg |> Array.average |})
let m = fullInfoWAvgs |> Array.map (fun i -> i.Ast, i.Avg) |> Map.ofArray
let elite =
  fullInfoWAvgs
  |> Array.sortByDescending _.Avg
  |> Array.map _.Ast

//genUpperTri elite

let analyzeUpperTri () =
  let mutable minsAcc = []
  let mutable maxsAcc = []
  let mutable avgsAcc = []
  let mutable elite = elite
  printfn $"{elite.Length}"
  let mutable upperTri = File.ReadAllBytes "/home/jinn/src/AutoAlpha/AutoAlpha/upperTri.smoosh" |> mkDecoder<float32 [] []> ()
  let names = elite |> Array.map (fun e -> $"{e}")
  Chart.Heatmap (upperTriToFull upperTri, rowNames=names, colNames=names)
  |> Chart.withSize (1500, 1500)
  |> Chart.saveHtml "./full.html"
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
    if elite.Length % 10 = 0 then
      Chart.Heatmap (upperTriToFull upperTri)
      |> Chart.withSize (1500, 1500)
      |> Chart.saveHtml $"./%03i{elite.Length}-pruned.html"
  elite |> Array.iter (fun x -> printfn $"{x}")
  printfn $"{elite.Length}"
  let names = elite |> Array.map (fun e -> $"%0.3f{m[e]}-{e}")
  Chart.Heatmap (upperTriToFull upperTri)
  |> Chart.withSize (1500, 1500)
  |> Chart.saveHtml $"./%03i{elite.Length}-pruned.html"
  Chart.Heatmap (upperTriToFull upperTri, rowNames=names, colNames=names)
  |> Chart.withSize (1500, 1500)
  |> Chart.saveHtml "./pruned.html"
  [ Chart.Line ([1..minsAcc.Length], minsAcc |> List.rev, Name="min")
    Chart.Line ([1..maxsAcc.Length], maxsAcc |> List.rev, Name="max")
    Chart.Line ([1..avgsAcc.Length], avgsAcc |> List.rev, Name="avg")
  ]
  |> Chart.combine
  |> Chart.saveHtml "curves.html"
  
analyzeUpperTri ()

let pruneFromTopCorr () =
  let files = Directory.EnumerateFiles "./2nd_charts" |> Seq.filter (fun f -> f.EndsWith ".html") |> Seq.toArray
  let mutable m : Map<int, Map<string, float>> = Map.empty
  for f in files do
    let splitPath = f.Split '/'
    let splitName = splitPath[splitPath.Length - 1].Split '-'
    let avg = float splitName[0]
    let horizon = int splitName[1]
    let ast = splitName[2].Replace( ".html", "")
    m <- m |> Map.change horizon (function | None -> Some (Map.empty.Add (ast, avg)) | Some s -> Some (s.Add (ast, avg)))

  let eliteLookup : Map<string, Ast.Ast> = elite |> Array.map (fun e -> $"{e}", e) |> Map.ofArray
  
  m |> Seq.iter (fun kv ->
    printfn $"{kv.Key}:"
    kv.Value
    |> Map.toArray
    |> Array.sortByDescending (fun (e,avg) -> avg * (1. / float eliteLookup[$"{e}"].Size))
    |> Array.take 10
    |> Array.iter (fun (k, v) -> printfn $"  {k}: {v}"))


//pruneFromTopCorr ()