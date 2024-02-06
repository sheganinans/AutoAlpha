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
    Test : Data []
  }
  
type ReturnByHorizon =
  {
    Horizon : int
    Ticker : string
    Train : Map<DateTime, float32 []>
    Test  : Map<DateTime, float32 []>
  }

let testTrainSplit (data : TickerData) : TrainTestSplit pseq =
    data |> PSeq.map (fun kv ->
      let ticker = kv.Key
      let data = kv.Value
      if not (Directory.Exists $"./charts/{ticker}") then Directory.CreateDirectory $"./charts/{ticker}" |> ignore
      let SPLIT = 0.8
      let TAKE = int (SPLIT * float data.Count)
      let trainDates = data |> Map.keys |> Seq.sort |> Seq.take TAKE |> Seq.toArray
      let testDates  = data |> Map.keys |> Seq.sort |> Seq.skip TAKE |> Seq.toArray
      let trainData = trainDates |> Array.map (fun d -> d, data[d])
      let testData  = testDates |> Array.map (fun d -> d, data[d])
      {
        Ticker = ticker
        Train = trainData |> Array.map (fun (date, refs) -> { Date = date; Refs = refs })
        Test  =  testData |> Array.map (fun (date, refs) -> { Date = date; Refs = refs })
      })

let toHorizon (horizon : int) (refs : Refs) : float32 [] =
  let app = Array.create (horizon-1) nanf
  let prices = refs["AvgPrices"]
  prices |> Array.windowed horizon |> Array.map (fun r -> (r[horizon-1] - r[0]) / r[0]) |> Array.append app

let toCorr (res : float32 []) (v : float32 []) : float32 =
  let zi = Array.zip res v |> Array.skipWhile (fun (a,b) -> Single.IsNaN a || Single.IsNaN b)
  let res, v = zi |> Array.unzip
  if res.Length = 0 then 0f else
    let ret = ArraySegmentUtils.pearsons (ArraySegment res) (ArraySegment v)
    if Single.IsNaN ret then 0f else ret

let toRefs (data: TickerData) : string [] =
  data |> Seq.head |> _.Value |> Seq.head |> _.Value |> Map.keys |> Array.ofSeq

let retsByHorizon (horizons : int []) (trainTestSplit : TrainTestSplit []) =
  horizons |> PSeq.collect (fun h ->
    trainTestSplit |> Array.map (fun tts ->
      let train = tts.Train |> Array.map (fun d -> d.Date, toHorizon h d.Refs)
      let test  = tts.Test  |> Array.map (fun d -> d.Date, toHorizon h d.Refs)
      (tts.Ticker, h),
      {
        Ticker = tts.Ticker
        Horizon = h 
        Train = train |> Map.ofArray
        Test = test |> Map.ofArray
      }))
  |> Map.ofSeq 

let train () =
  let data = readData ()
  let refs = toRefs data
  let pop = NextGen.genLevel1 refs
  let trainTestSplit = testTrainSplit data |> Array.ofSeq
  let dataByTicker = trainTestSplit |> Array.groupBy _.Ticker |> Map.ofArray

  let ssas = pop |> Array.mapi (fun i c -> i, SSAEval.compile c)
  dataByTicker |> PSeq.collect (fun kv ->
    let ticker, trainTestSplits = kv.Key, kv.Value
    printfn $"eval: {ticker}"
    ssas |> Array.collect (fun (i, ssa) ->
      trainTestSplits |> Array.collect (fun tts ->
        let train, ticker = tts.Train, tts.Ticker
        train |> Array.map (fun data ->
          let refs, date = data.Refs, data.Date
          let len = refs |> Seq.head |> _.Value.Length
          (ticker, date), {| Ast = pop[i]; Res = SSAEval.eval len {Refs = refs} ssa|}))))
  |> Map.ofSeq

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
  