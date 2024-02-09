open System
open System.IO
open AutoAlphaLib
open AutoAlphaLib.Evolution
open FSharp.Collections.ParallelSeq
open Plotly.NET
open Smoosh.Encoder
open Smoosh.Decoder

let readData () =
  let dec = mkDecoder<TickerData> ()
  File.ReadAllBytes "./data.smoosh" |> dec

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
  |> Array.append (Array.create (horizon-1) nanf)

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

let PHI = 1.6180339887498948482045868343656381177203091798057628621354486227

let _horizons = Array.init 8 (fun i -> int <| 2. * (PHI**(float i)))

_horizons |> Array.iter (printfn "%A")

let train () =
  let data = readData ()
  let refs = toRefs data
  let pop = NextGen.genLevel1 refs
  let trainTestSplit = trainTestSplit data |> Array.ofSeq
  let horizons = _horizons
  let rets = retsByHorizon horizons trainTestSplit
  let dataByTicker = trainTestSplit |> Array.groupBy _.Ticker |> Map.ofArray
  let ssas = pop |> Array.mapi (fun i c -> i, SSAEval.compile c)

  dataByTicker |> PSeq.collect (fun kv ->
    let ticker, trainTestSplits = kv.Key, kv.Value
    printfn $"eval: {ticker}"
    ssas |> Array.collect (fun (i, ssa) ->
      trainTestSplits |> Array.collect (fun tts ->
        tts.Train |> Array.map (fun data ->
          let len = data |> _.Refs |> Seq.head |> _.Value.Length
          let res = SSAEval.eval len {Refs = data.Refs} ssa
          {
            Ticker = tts.Ticker
            Date = data.Date
            Ast = pop[i]
            Corrs =
              horizons
              |> Array.map (fun h -> h, toCorr res rets[tts.Ticker, h].Train[data.Date])
              |> Map.ofArray
          }))))

type EvalResMap = Map<string * DateTime, EvalRes>

let train_old () =
  let data = readData ()
  let refs = data |> Seq.head |> _.Value |> Seq.head |> _.Value |> Map.keys |> Array.ofSeq
  let pop = NextGen.genLevel1 refs
  let ssas = ([|0..pop.Length-1|], pop) ||> Array.map2 (fun i c -> i, SSAEval.compile c)
  let enc = mkEncoder<EvalRes [] []> ()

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
    let retHorizons = _horizons
    let testRets =
      trainData |> Array.map (fun (d, data) ->
        let prices = data["AvgPrices"]
        d,
        (retHorizons |> Array.map (fun h ->
          let app = Array.create (h-1) nanf
          h,
          prices |> Array.windowed h |> Array.map (fun r -> (r[h-1] - r[0]) / r[0]) |> Array.append app))
        |> Map.ofArray) |> Map.ofArray
    //let testData  = testDates |> Array.map (fun d -> d, data[d])
    printfn $"eval: {ticker}"
    let res = ssas |> Array.map (fun (i, ssa) -> 
      trainData |> Array.map (fun d ->
        let date, data = d
        let res = SSAEval.eval (data |> Seq.head |> _.Value.Length) {Refs = data} ssa
        {
          Ticker = ticker
          Date = date
          Ast = pop[i]
          Corrs = testRets[date] |> Map.map (fun _ v ->
            let zi = Array.zip res v |> Array.skipWhile (fun (a,b) -> Single.IsNaN a || Single.IsNaN b)
            let res, v = zi |> Array.unzip
            if res.Length = 0 then nanf else ArraySegmentUtils.pearsons (ArraySegment res) (ArraySegment v))
        }))
    File.WriteAllBytes ($"./train_eval_res/{ticker}.smoosh", enc res |> Array.ofSeq))

train_old ()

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
          let twos = corrs |> Array.map (fun c -> c[2])
          let fives = corrs |> Array.map (fun c -> c[5])
          let tens = corrs |> Array.map (fun c -> c[10])
          yield (expr[0].Ast, 2), twos
          yield (expr[0].Ast, 5), fives
          yield (expr[0].Ast, 10), tens
      |])
    |> PSeq.groupBy fst
    |> PSeq.map (fun (k, vs) ->
      let vs = vs |> Seq.map snd |> Array.ofSeq |> Array.collect id |> Array.filter (fun n -> not (Single.IsNaN n || Single.IsInfinity n))
      if vs.Length < 100 then None else Some {| Key = k; Value = vs; Avg = vs |> Array.average |})
    |> PSeq.choose id
    |> Seq.toArray
  
  res
  |> Array.filter (fun x -> abs x.Avg > 0.1f)
  |> Array.groupBy (_.Key >> snd)
  |> Array.map (fun (k, v) -> k, v |> Array.map (_.Avg >> abs) |> Array.average)
  |> Array.sortByDescending snd
  |> Array.iter (fun (k, v) -> printfn $"{k}: {v}")
  
  res
  |> PSeq.iter (fun x ->
    let ast, i = x.Key
    Chart.Histogram x.Value
    |> Chart.withTitle $"{i}s"
    |> Chart.saveHtml $"./train_charts/%0.5f{x.Avg}-{i}-{ast}.html")
  
eval_stats ()