module AutoAlphaLib.Evolution

open System

open System.Collections.Generic
open System.IO
open AutoAlphaLib.Ast
open AutoAlphaLib.SSAEval
open FSharp.Collections.ParallelSeq
open K4os.Compression.LZ4.Internal
open K4os.Compression.LZ4.Streams
open ParquetSharp
open Plotly.NET

type Field =
  | Counts
  | Volumes
  | AvgPrices
  | BidSizeSums
  | BidSizeAvgs
  | BidAvgs
  | BifPriceDiff
  | AskSizeSums
  | AskSizeAvgs
  | AskAvgs
  | AskPriceDiff
  | SpreadAvgs

type Accessor =
  {
    Ticker : string
    Date   : DateTime
    Field  : Field
  }

type Var = Var of string

type RealizedRefs =
  {
    Ctx          : Map<Var, float32 []>
    ToUnderlying : Map<Var, Accessor>
  }

type Id = Guid

type Individual =
  {
    Id      : Id
    Refs    : RealizedRefs
    Ast     : Ast.Ast
    SSA     : SSA
  }

type Generation =
  {
    Gen : Individual []
  }

type Stats =
  {
    Child   : Id
    Novelty : float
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
  
//let fs = [|0; 1; 2; 3; 4; 5|] |> Array.map (fun n -> float32 (Math.Pow (10., float n)))

//let ns = [|2; 4; 6; 8; 10|] |> Array.map (fun n -> n * n)

module Seq =
  let length (source: seq<'T>) =
    use e = source.GetEnumerator()
    let mutable state = 0uL
    while e.MoveNext() do state <- state + 1uL
    state

let evolve () =
  let dir = "/home/jinn/src/AutoAlpha/full_data/FB/"
  let dataMap = 
    Directory.GetFiles dir
    |> Array.filter (fun f -> f.EndsWith ".parquet.lz4")
    |> PSeq.map (fun f ->
      let d = ((f.Split '/' |> Array.last).Split('.')[0]).Split '-'
      DateTime (int d[0], int d[1], int d[2]))
    |> PSeq.map (fun d ->
      let f = $"{dir}/{d.Year}-%02i{d.Month}-%02i{d.Day}.parquet.lz4"
      use source = LZ4Stream.Decode (File.OpenRead f)
      use ms = new MemoryStream ()
      source.CopyTo ms
      use file = new ParquetFileReader (ms)
      use rowGroup = file.RowGroup 0
      let n = int rowGroup.MetaData.NumRows
      let timeOfTrade = rowGroup.Column(0).LogicalReader<DateTime>().ReadAll (int rowGroup.MetaData.NumRows)
      let timeWithIdx =
        timeOfTrade
        |> Array.zip [|0..timeOfTrade.Length-1|]
        |> Array.filter (fun (_, x) -> x.TimeOfDay >= TimeSpan (9, 30, 0) && x.TimeOfDay < TimeSpan (16, 0, 0))
        |> Array.groupBy (fun (_, x) -> x.Hour, x.Minute)
        |> Array.map snd
      let size    = rowGroup.Column(2).LogicalReader<uint>().ReadAll   n |> Array.map float32
      let price   = rowGroup.Column(4).LogicalReader<float>().ReadAll  n |> Array.map float32
      let bidSize = rowGroup.Column(6).LogicalReader<uint>().ReadAll   n |> Array.map float32
      let bid     = rowGroup.Column(7).LogicalReader<float>().ReadAll  n |> Array.map float32
      let askSize = rowGroup.Column(9).LogicalReader<uint>().ReadAll   n |> Array.map float32
      let ask     = rowGroup.Column(10).LogicalReader<float>().ReadAll n |> Array.map float32
      let lastTime = timeWithIdx |> Array.last |> Array.last |> snd
      
      let n = (TimeSpan (lastTime.Hour, lastTime.Hour, lastTime.Minute) - TimeSpan (9, 30, 0)).TotalMinutes |> int
      
      let times = Array.init n (fun i ->
        let ts = TimeSpan(9, 30, 0).Add (TimeSpan (0, i+1, 0))
        DateTime (d.Year, d.Month, d.Day, ts.Hours, ts.Minutes, 0))
      
      let counts       = Array.create n 0f
      let volumes      = Array.create n 0f
      let avgPrices    = Array.create n 0f
      let bidSizeSums  = Array.create n 0f
      let bidSizeAvgs  = Array.create n 0f
      let bidAvgs      = Array.create n 0f
      let bidPriceDiff = Array.create n 0f
      let askSizeSums  = Array.create n 0f
      let askSizeAvgs  = Array.create n 0f
      let askAvgs      = Array.create n 0f
      let askPriceDiff = Array.create n 0f
      let spreadAvgs   = Array.create n 0f
      
      let mutable currTime = TimeSpan (9, 30, 0)
      let mutable i = 0
      let noPrev () =
        avgPrices[0]  <- float32 price[0]
        bidAvgs[0]    <- float32 bid[0]
        askAvgs[0]    <- float32 ask[0]
        spreadAvgs[0] <- float32 (ask[0] - bid[0])
      let prev (j : int) =
        avgPrices[j]  <- avgPrices[j-1]
        bidAvgs[j]    <- bidAvgs[j-1]
        askAvgs[j]    <- askAvgs[j-1]
        spreadAvgs[j] <- spreadAvgs[j-1]
      for j=0 to n-1 do
        // HACK: missing data???
        if i = timeWithIdx.Length then prev j
        else
          let row = timeWithIdx[i]
          let fstIdx, _ = row[0]
          let lastIdx, last = row[row.Length-1]
          let sizes    =    size[fstIdx..lastIdx]
          let prices   =   price[fstIdx..lastIdx]
          let bidSizes = bidSize[fstIdx..lastIdx]
          let bids     =     bid[fstIdx..lastIdx]
          let askSizes = askSize[fstIdx..lastIdx]
          let asks     =     ask[fstIdx..lastIdx]
          if last.Hour = currTime.Hours && last.Minute = currTime.Minutes then
            i <- i + 1
            counts[j]       <- lastIdx - fstIdx |> float32
            volumes[j]      <- sizes |> Array.sum |> float32
            avgPrices[j]    <- prices |> Array.average |> float32
            bidSizeSums[j]  <- bidSizes |> Array.sum |> float32
            bidSizeAvgs[j]  <- bidSizes |> Array.map float |> Array.average |> float32
            bidAvgs[j]      <- bids |> Array.average |> float32
            bidPriceDiff[j] <- (prices, bids) ||> Array.map2 (fun p b -> p - b) |> Array.average |> float32
            askSizeSums[j]  <- askSizes |> Array.sum |> float32
            askSizeAvgs[j]  <- askSizes |> Array.map float |> Array.average |> float32
            askAvgs[j]      <- asks |> Array.average |> float32
            askPriceDiff[j] <- (prices, asks) ||> Array.map2 (fun p a -> a - p) |> Array.average |> float32
            spreadAvgs[j]   <- (asks, bids) ||> Array.map2 (fun a b -> a - b) |> Array.average |> float32
          else if j = 0 then noPrev () else prev j
          currTime <- currTime.Add (TimeSpan (0, 1, 0))
      
      d, Map.empty
           .Add("Counts", counts)
            .Add("Volumes", volumes)
            .Add("AvgPrices", avgPrices)
            .Add("BidSizeSums", bidSizeSums)
            .Add("BidSizeAvgs", bidSizeAvgs)
            .Add("BidAvgs", bidAvgs)
            .Add("BidPriceDiff", bidPriceDiff)
            .Add("AskSizeSums", askSizeSums)
            .Add("AskSizeAvgs", askSizeAvgs)
            .Add("AskAvgs", askAvgs)
            .Add("AskPriceDiff", askPriceDiff)
            .Add("SpreadAvgs", spreadAvgs))
    |> Map.ofSeq

  let SPLIT = 0.8
  let TAKE = int (SPLIT * float dataMap.Count)
  let trainDates = dataMap |> Map.keys |> Seq.sort |> Seq.take TAKE
  let testDates  = dataMap |> Map.keys |> Seq.sort |> Seq.skip TAKE
  let trainData = trainDates |> Seq.map (fun d -> d, dataMap[d]) |> Seq.toArray
  let testData  = testDates  |> Seq.map (fun d -> d, dataMap[d]) |> Seq.toArray
  let refs = trainData |> Seq.head |> snd |> Map.keys |> Array.ofSeq
  let pop = NextGen.genLevel1 refs // |> NextGen.nextGen
  // let enc = mkEncoder<Ast []>()
  // (
  //   use sw = new StreamWriter "./init_pop.smoosh"
  //   sw.Write (enc (pop |> Array.ofSeq))
  //   sw.Flush ()
  // )
  // printfn "pop written."
  let l = pop |> Seq.length
  let now = DateTime.Now
  printfn $"{l}"  
  trainData |> PSeq.iter (fun (date, d) ->
    if not <| Directory.Exists $"./charts/{date}" then Directory.CreateDirectory $"./charts/{date}" |> ignore
    let len = d |> Seq.head |> _.Value |> Array.length
    let mutable i = 0
    let mutable now2 = DateTime.Now
    //let eval = eval { Refs = d }
    for kv in d do
      Chart.Line ([|1..kv.Value.Length|], kv.Value)
      |> Chart.saveHtml $"./charts/{date}/{kv.Key}.html"
    for individual in pop do
      i <- i + 1
      if i % 100_000 = 0  then
        let perc = (float i / float l) * 100.
        let tot = DateTime.Now - now
        printfn $"{i}, {len}: %0.4f{perc}%% in tot: {tot}, last 100k: {DateTime.Now - now2}, est: {(100. - perc) / perc * tot}"
        now2 <- DateTime.Now
      let ssa = compile individual
      let res = eval (d |> Seq.head |> _.Value.Length) { Refs = d } ssa
      let nonNan = len - (res
                          |> Array.filter (fun x ->
                              Single.IsNaN x
                            || x = 0f
                            || x = Single.NegativeInfinity
                            || x = Single.PositiveInfinity)
                          |> Array.length)
      Chart.Line ([|1..res.Length|], res, Name="Predicted")
      |> Chart.saveHtml $"./charts/{date}/%03i{nonNan}-{individual}.html"
      ()
      )