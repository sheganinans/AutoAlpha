module MyApp.Tests

open System

open System.IO
open Expecto
open FSharp.Collections.ParallelSeq
open FsCheck
open FsCheck.FSharp
open K4os.Compression.LZ4.Streams
open ParquetSharp
open Plotly.NET

open AutoAlphaLib
open AutoAlphaLib.Ast

module DUHelper =
  open Microsoft.FSharp.Reflection
  let unionCases<'T> () =
    typeof<'T>
    |> FSharpType.GetUnionCases
    |> Seq.map (fun x -> FSharpValue.MakeUnion (x, Array.zeroCreate(x.GetFields().Length)) :?> 'T)

let WIN = 1_000u

let SubExpr = Binary {| Fn = Add; A = Ref "foo"; B = Const 2f |}
let ExtExpr = Agg {|
  Fn = ArgMin
  N = WIN
  A = Trig {|
    Fn = Sin
    A = Binary {|
      Fn = Mul
      A = Agg {| Fn = Max; N = WIN; A = SubExpr |}
      B = Agg {| Fn = ArgMax; N = WIN; A = SubExpr |} |} |} |}
let Expr = Binary {| Fn = Add; A = ExtExpr; B = Trig {| Fn = Sin; A = ExtExpr |} |}
  
type AggregateInfo =
  {
    Ticker       : string
    Date         : DateTime
    Time         : DateTime []
    Counts       : float32 []
    Volumes      : float32 []
    AvgPrices    : float32 []
    BidSizeSums  : float32 []
    BidSizeAvgs  : float32 []
    BidAvgs      : float32 []
    BidPriceDiff : float32 []
    AskSizeSums  : float32 []
    AskSizeAvgs  : float32 []
    AskAvgs      : float32 []
    AskPriceDiff : float32 []
    SpreadAvgs   : float32 []
  }

let nums () =
  Directory.GetDirectories "../BasicStats/full_data"
  //|> Array.take 1
  |> Array.filter (fun f -> not (f.Contains "PCRX")) // HACK: Why does one day have only after hours data???
  |> PSeq.iter (fun dir ->
    Directory.GetFiles dir
    |> Array.filter (fun x -> x.EndsWith ".parquet.lz4")
    |> Array.map (fun f ->
      let d = ((f.Split '/' |> Array.last).Split('.')[0]).Split '-'
      DateTime (int d[0], int d[1], int d[2]))
    |> Array.iter (fun d ->
      let f = $"{dir}/{d.Year}-%02i{d.Month}-%02i{d.Day}.parquet.lz4"
      use source = LZ4Stream.Decode (File.OpenRead f)
      use ms = new MemoryStream ()
      source.CopyTo ms
      use file = new ParquetFileReader (ms)
      use rowGroup = file.RowGroup 0
      let timeOfTrade = rowGroup.Column(0).LogicalReader<DateTime>().ReadAll (int rowGroup.MetaData.NumRows)
      let timeWithIdx =
        timeOfTrade
        |> Array.zip [|0..timeOfTrade.Length-1|]
        |> Array.filter (fun (_, x) -> x.TimeOfDay >= TimeSpan (9, 30, 0) && x.TimeOfDay < TimeSpan (16, 0, 0))
        |> Array.groupBy (fun (_, x) -> x.Hour, x.Minute)
        |> Array.map snd
      let size    = rowGroup.Column(2).LogicalReader<uint>().ReadAll (int rowGroup.MetaData.NumRows)
      let price   = rowGroup.Column(4).LogicalReader<float>().ReadAll (int rowGroup.MetaData.NumRows)
      let bidSize = rowGroup.Column(6).LogicalReader<uint>().ReadAll (int rowGroup.MetaData.NumRows)
      let bid     = rowGroup.Column(7).LogicalReader<float>().ReadAll (int rowGroup.MetaData.NumRows)
      let askSize = rowGroup.Column(9).LogicalReader<uint>().ReadAll (int rowGroup.MetaData.NumRows)
      let ask     = rowGroup.Column(10).LogicalReader<float>().ReadAll (int rowGroup.MetaData.NumRows)
      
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
      let ticker = f.Split('/')[3]
      let cols : Column [] =
        [|
          Column<DateTime> "time"
          Column<float32> "counts"
          Column<float32> "volumes"
          Column<float32> "avgPrices"
          Column<float32> "bidSizeSums"
          Column<float32> "bidSizeAvgs"
          Column<float32> "bidAvgs"
          Column<float32> "bidPriceDiff"
          Column<float32> "askSizeSums"
          Column<float32> "askSizeAvgs"
          Column<float32> "askAvgs"
          Column<float32> "askPriceDiff"
          Column<float32> "spreadAvgs"
        |]
      if not <| Directory.Exists $"./minute_data/{ticker}" then Directory.CreateDirectory $"./minute_data/{ticker}" |> ignore
      (
        use f = new ParquetFileWriter ($"""./minute_data/{ticker}/%02i{d.Year}-%02i{d.Month}-%02i{d.Day}.parquet""", cols)
        use rowGroup = f.AppendRowGroup ()
        use w = rowGroup.NextColumn().LogicalWriter<DateTime>() in w.WriteBatch times
        use w = rowGroup.NextColumn().LogicalWriter<float32>() in w.WriteBatch counts
        use w = rowGroup.NextColumn().LogicalWriter<float32>() in w.WriteBatch volumes
        use w = rowGroup.NextColumn().LogicalWriter<float32>() in w.WriteBatch avgPrices
        use w = rowGroup.NextColumn().LogicalWriter<float32>() in w.WriteBatch bidSizeSums
        use w = rowGroup.NextColumn().LogicalWriter<float32>() in w.WriteBatch bidSizeAvgs
        use w = rowGroup.NextColumn().LogicalWriter<float32>() in w.WriteBatch bidAvgs
        use w = rowGroup.NextColumn().LogicalWriter<float32>() in w.WriteBatch bidPriceDiff
        use w = rowGroup.NextColumn().LogicalWriter<float32>() in w.WriteBatch askSizeSums
        use w = rowGroup.NextColumn().LogicalWriter<float32>() in w.WriteBatch askSizeAvgs
        use w = rowGroup.NextColumn().LogicalWriter<float32>() in w.WriteBatch askAvgs
        use w = rowGroup.NextColumn().LogicalWriter<float32>() in w.WriteBatch askPriceDiff
        use w = rowGroup.NextColumn().LogicalWriter<float32>() in w.WriteBatch spreadAvgs
      )
      printfn $"{f}"
      // {
      //   Ticker       = ticker
      //   Date         = d
      //   Time         = times
      //   Counts       = counts
      //   Volumes      = volumes
      //   AvgPrices    = avgPrices
      //   BidSizeSums  = bidSizeSums
      //   BidSizeAvgs  = bidSizeAvgs
      //   BidAvgs      = bidAvgs
      //   BidPriceDiff = bidPriceDiff 
      //   AskSizeSums  = askSizeSums
      //   AskSizeAvgs  = askSizeAvgs
      //   AskAvgs      = askAvgs
      //   AskPriceDiff = askPriceDiff 
      //   SpreadAvgs   = spreadAvgs
      // }
      ))

open Evolution

let readFrom (ticker : string) (d : DateTime) (a : Accessor) : float32 [] =
  use file = new ParquetFileReader ($"./minute_data/{ticker}/%02i{d.Year}-%02i{d.Month}-%02i{d.Day}.parquet")
  use rowGroup = file.RowGroup 0
  (match a.Field with
  | Counts       -> rowGroup.Column 1 
  | Volumes      -> rowGroup.Column 2
  | AvgPrices    -> rowGroup.Column 3
  | BidSizeSums  -> rowGroup.Column 4
  | BidSizeAvgs  -> rowGroup.Column 5
  | BidAvgs      -> rowGroup.Column 6
  | BifPriceDiff -> rowGroup.Column 7
  | AskSizeSums  -> rowGroup.Column 8
  | AskSizeAvgs  -> rowGroup.Column 9
  | AskAvgs      -> rowGroup.Column 10
  | AskPriceDiff -> rowGroup.Column 11
  | SpreadAvgs   -> rowGroup.Column 12).LogicalReader<float32>().ReadAll (int rowGroup.MetaData.NumRows)

let lookup (m : Map<string * DateTime, AggregateInfo>) (a : Accessor) : float32 [] =
  let data = m[a.Ticker, a.Date]
  match a.Field with
  | Counts       -> data.Counts
  | Volumes      -> data.Volumes
  | AvgPrices    -> data.AvgPrices
  | BidSizeSums  -> data.BidSizeSums
  | BidSizeAvgs  -> data.BidSizeAvgs
  | BidAvgs      -> data.BidAvgs
  | BifPriceDiff -> data.BidPriceDiff
  | AskSizeSums  -> data.AskSizeSums
  | AskSizeAvgs  -> data.AskSizeAvgs
  | AskAvgs      -> data.AskAvgs
  | AskPriceDiff -> data.AskPriceDiff
  | SpreadAvgs   -> data.SpreadAvgs

let exp = Binary {| Fn = BinaryFn.Div; A = Ref "A"; B = Ref "B" |}

let c = SSAEval.compile exp

c |> Array.iter (printfn "%A")

let ctx : SSAEval.Ctx =
  {
    Refs = Map.empty
             .Add("A", Array.init 300 (fun i -> float32 <| sin (float i / 20.)))
             .Add("B", Array.init 300 (fun i -> float32 <| cos (float i / 20.)))
  }

let res = SSAEval.eval ctx c

// Chart.Line ([|1..300|], res)
// |> Chart.saveHtml "test.html"

evolve ()
