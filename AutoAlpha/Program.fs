open System
open System.IO
open AutoAlphaLib
open AutoAlphaLib.Evolution
open FSharp.Collections.ParallelSeq
open Plotly.NET
open Smoosh.Encoder
open Smoosh.Decoder

let saveData () =
  let data = readFiles "/home/jinn/src/AutoAlpha/full_data" [|"FB"; "AAPL"|]
  let enc = mkEncoder<TickerData> ()
  printfn "writing data..."
  File.WriteAllBytes ("./data.smoosh", enc data |> Array.ofSeq)
  printfn "done"

//saveData ()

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
      let testData  = testDates |> Array.map (fun d -> d, data[d])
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

let train () =
  let data = readData ()
  let refs = toRefs data
  let pop = NextGen.genLevel1 refs
  let trainTestSplit = trainTestSplit data |> Array.ofSeq
  let horizons = [|2;5;10|]
  let rets = retsByHorizon horizons trainTestSplit
  let dataByTicker = trainTestSplit |> Array.groupBy _.Ticker |> Map.ofArray
  let ssas = pop |> Array.mapi (fun i c -> i, SSAEval.compile c)

  dataByTicker |> PSeq.collect (fun kv ->
    let ticker, trainTestSplits = kv.Key, kv.Value
    printfn $"eval: {ticker}"
    let len = trainTestSplit |> Seq.head |> _.Train |> Seq.head |> _.Refs |> Seq.head |> _.Value.Length
    ssas |> Array.collect (fun (i, ssa) ->
      trainTestSplits |> Array.collect (fun tts ->
        tts.Train |> Array.map (fun data ->
          let res = SSAEval.eval len {Refs = data.Refs} ssa
          {|
            Ticker = tts.Ticker
            Date = data.Date
            Ast = pop[i]
            Corrs =
              horizons
              |> Array.map (fun h -> h, try toCorr res rets[tts.Ticker, h].Train[data.Date] with _ -> nanf)
              |> Map.ofArray
          |}))))

train () |> Seq.length |> printfn "%A"

let train_old () =
  let data = readData ()
  let refs = data |> Seq.head |> _.Value |> Seq.head |> _.Value |> Map.keys |> Array.ofSeq
  let pop = NextGen.genLevel1 refs
  let ssas = ([|0..pop.Length-1|], pop) ||> Array.map2 (fun i c -> i, SSAEval.compile c)
  
  let ret =
    data |> Seq.take 10 |> PSeq.map (fun kv ->
      let ticker = kv.Key
      let data = kv.Value
      if not (Directory.Exists $"./charts/{ticker}") then Directory.CreateDirectory $"./charts/{ticker}" |> ignore
      let SPLIT = 0.8
      let TAKE = int (SPLIT * float data.Count)
      let trainDates = data |> Map.keys |> Seq.sort |> Seq.take TAKE |> Seq.toArray
      let testDates  = data |> Map.keys |> Seq.sort |> Seq.skip TAKE |> Seq.toArray
      let trainData = trainDates |> Array.map (fun d -> d, data[d])
      let retHorizons = [|2;5;10|]
      let trainRets =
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
      ssas |> Array.map (fun (i, ssa) -> 
        trainData |> Array.map (fun d ->
          let date, data = d
          let res = SSAEval.eval (data |> Seq.head |> _.Value.Length) {Refs = data} ssa
          {|
            PopIdx = i
            Corrs = trainRets[date] |> Map.map (fun _ v ->
              let zi = Array.zip res v |> Array.skipWhile (fun (a,b) -> Single.IsNaN a || Single.IsNaN b)
              let res, v = zi |> Array.unzip
              if res.Length = 0 then 0f else
                let ret = ArraySegmentUtils.pearsons (ArraySegment res) (ArraySegment v)
                if Single.IsNaN ret then 0f else ret)
          |})))

  ret |> Seq.iter (fun vs ->
    vs |> Array.iter (fun v ->
      v |> Array.iter (fun vs ->
        vs.Corrs
        |> Seq.sortByDescending (fun kv -> abs kv.Value)
        |> Seq.truncate 10
        |> Seq.iter (fun kv -> printfn $"{pop[vs.PopIdx]}\n  {kv.Key} {kv.Value}"))))
  