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

// type AstGen () =
//   static member Ast () : Arbitrary<Ast> =
//     let    trigFns = DUHelper.unionCases<   TrigFn>() |> Array.ofSeq |> Array.map Gen.constant |> Gen.oneof
//     let   unaryFns = DUHelper.unionCases<  UnaryFn>() |> Array.ofSeq |> Array.map Gen.constant |> Gen.oneof
//     let  binaryFns = DUHelper.unionCases< BinaryFn>() |> Array.ofSeq |> Array.map Gen.constant |> Gen.oneof
//     let logicalFns = DUHelper.unionCases<LogicalFn>() |> Array.ofSeq |> Array.map Gen.constant |> Gen.oneof
//     let    mathFns = DUHelper.unionCases<   MathFn>() |> Array.ofSeq |> Array.map Gen.constant |> Gen.oneof
//     let     aggFns = DUHelper.unionCases<    AggFn>() |> Array.ofSeq |> Array.map Gen.constant |> Gen.oneof
//     let    agg2Fns = DUHelper.unionCases<   Agg2Fn>() |> Array.ofSeq |> Array.map Gen.constant |> Gen.oneof
//     let arbFloat =
//       ArbMap.defaults
//       |> ArbMap.generate<float32>
//       |> Gen.filter (fun x -> not (Single.IsInfinity x || Single.IsNegativeInfinity x || Single.IsNaN x))
//     let arbInt   = Gen.choose (1, 50)
//     let rec tree' s = 
//       match s with
//       | 0 ->
//         Gen.oneof [
//           ArbMap.defaults |> ArbMap.generate<string>  |> Gen.map Ref
//           ArbMap.defaults |> ArbMap.generate<float32> |> Gen.map Const ]
//       | n when n  > 0 -> 
//         Gen.oneof [
//           tree' 0
//           Gen.map2 (fun f a   ->     Trig {| Fn =  f;        A = a        |})    trigFns                        (tree' (n-1))
//           Gen.map2 (fun f a   ->    Unary {| Fn =  f;        A = a        |})   unaryFns                        (tree' (n-1))
//           let subtree = tree' (n / 2)
//           Gen.map3 (fun f a b ->   Binary {| Fn =  f;        A = a; B = b |})  binaryFns          subtree       subtree
//           Gen.map3 (fun f a b ->  Logical {| Fn =  f;        A = a; B = b |}) logicalFns          subtree       subtree
//           Gen.map3 (fun fn f a ->    Math {| Fn = fn; F = f; A = a        |})    mathFns arbFloat (tree' (n-1))
//           //Gen.map3 (fun f n a ->     Agg {| Fn = f; N = n; A = a        |})     aggFns arbInt   subtree
//           //Gen.map4 (fun f n a b ->  Agg2 {| Fn = f; N = n; A = a; B = b |})    agg2Fns arbInt   subtree       subtree
//         ]
//       | _ -> invalidArg "s" "Only positive arguments are allowed"
//     Gen.sized tree' |> Arb.fromGen
//
// let properties =
//   testList "Ast Tests" [
//     testPropertyWithConfig
//       { FsCheckConfig.defaultConfig with endSize = 10; maxTest = 20; arbitrary = [typeof<AstGen>] }
//       "Equality" <|
//         fun ast ->
//           let sampleData = [|0f..999f|]
//           let ctx =
//             let refs = ast.Refs
//             if refs |> List.length = 0
//             then Map.empty.Add ("foo", sampleData)
//             else refs |> List.map (fun k -> k, sampleData) |> Map.ofList
//           let x =   ReferenceEval.eval ctx ast
//           //let y =     ClosureEval.eval ctx ast
//           let z =    SSAEval.eval ctx (SSAEval.compile ast)
//           if sampleData.Length <> x.Length then failtestf $"wrong output length: {sampleData.Length} {x.Length}"
//           if (*x.Length <> y.Length ||*) x.Length <> z.Length
//           then failwithf $"wrong length: {x.Length} {z.Length}"
//           //then failwithf $"wrong length: {x.Length} {y.Length} {z.Length}"
//           let check x y =
//             if Single.IsNaN x && Single.IsNaN y then ()
//             else
//               if Numerical.fuzzyEq x y then ()
//               else failtestf $"Results are not equal: {x} {y}"
//           try
//             //(x, y) ||> Array.iter2 check
//             (x, z) ||> Array.iter2 check
//           with err ->
//             [
//               Chart.Line ([|0..x.Length-1|], x, Name="reference")
//               //Chart.Line ([|0..y.Length-1|], y, Name="closure")
//               Chart.Line ([|0..z.Length-1|], z, Name="dispatching")
//             ]
//             |> Chart.combine
//             |> Chart.saveHtml "./err.html"
//             raise err
//   ]
//
// // Tests.runTestsWithCLIArgs [] [||] properties |> ignore
//
// let x01 = Agg {| Fn = AggFn.Delay; N = 3; A = Ref "foo" |}
// let x02 = Agg {| Fn = AggFn.Delta; N = 3; A = Ref "foo" |}
// let x03 = Agg {| Fn = AggFn.Max; N = 3; A = Ref "foo" |}
// let x04 = Agg {| Fn = AggFn.Min; N = 3; A = Ref "foo" |}
// let x05 = Agg {| Fn = AggFn.Prd; N = 3; A = Ref "foo" |}
// let x06 = Agg {| Fn = AggFn.Sum; N = 3; A = Ref "foo" |}
// let x07 = Agg {| Fn = AggFn.Variance; N = 3; A = Ref "foo" |}
// let x08 = Agg {| Fn = AggFn.ArgMax; N = 3; A = Ref "foo" |}
// let x09 = Agg {| Fn = AggFn.ArgMin; N = 3; A = Ref "foo" |}
// let x10 = Agg {| Fn = AggFn.MA; N = 3; A = Ref "foo" |}
// let x11 = Agg2 {| Fn = Agg2Fn.Covariance; N = 3; A = Ref "foo"; B = Ref "foo" |}
// let x12 = Agg {| Fn = AggFn.ExpMA; N = 3; A = Ref "foo" |}
// let x13 = Agg {| Fn = AggFn.GeomMA; N = 3; A = Ref "foo" |}
// let x14 = Agg {| Fn = AggFn.HarmMA; N = 3; A = Ref "foo" |}
// let x15 = Math {| Fn = MathFn.Pow; F = 3f; A = Ref "foo" |}
// let x16 = Math {| Fn = MathFn.Root; F = 3f; A = Ref "foo" |}
// let x17 = Math {| Fn = MathFn.Log; F = 3f; A = Ref "foo" |}
//
//
// let test (x : Ast) =
//   let ctx = Map.empty.Add ("foo", Array.append (Array.append [|0f..5f|] [|nanf|]) [|7f..15f|])
//   let f =
//     match x with
//     | Trig f -> $"{f.Fn}"
//     | Unary f -> $"{f.Fn}"
//     | Binary f -> $"{f.Fn}"
//     | Logical f -> $"{f.Fn}"
//     | Math f -> $"{f.Fn}"
//     | Agg f -> $"{f.Fn}"
//     | Agg2 f -> $"{f.Fn}"
//   let a =   ReferenceEval.eval ctx x
//   //let b =     ClosureEval.eval ctx x
//   //let c = DispatchingEval.eval ctx x
//   let c =    SSAEval.eval ctx (SSAEval.compile x)
//
//   printfn $"{f}: {a.Length} {c.Length}"
//   a |> Array.iter (printf "%0.01f ")
//   printfn ""
//   //b |> Array.iter (printf "%0.01f ")
//   //printfn ""
//   c |> Array.iter (printf "%0.01f ")
//   printfn "\n"
//   [
//     Chart.Line ([|0..a.Length-1|], a, Name="reference")
//     //Chart.Line ([|0..b.Length-1|], b, Name="closure")
//     Chart.Line ([|0..c.Length-1|], c, Name="ssa")
//   ]
//   |> Chart.combine
//   |> Chart.withTitle $"{f}: {(a, c)
//                                 ||> Array.fold2 (fun acc a b -> acc && Numerical.fuzzyEq a b) true}
//  {(a, c) ||> Array.fold2 (fun acc a c -> acc && Numerical.fuzzyEq a c) true}"
//     |> Chart.saveHtml $"./{f}.html"
//
// // test x01
// // test x02
// // test x03
// // test x04
// // test x05
// // test x06
// // test x07
// // test x08
// // test x09
// // test x10
// // test x11
// // test x12
// // test x13
// // test x14
// // test x15
// // test x16
// // test x17
//
let SubExpr = Binary {| Fn = Add; A = Ref (Ref.Ref "R"); B = Const (Const.Const "C") |}
let ExtExpr = Agg {|
  Fn = ArgMin
  N = N "N1"
  A = Trig {|
    Fn = Sin
    A = Binary {|
      Fn = Mul
      A = Agg {| Fn = Max; N = N "N2"; A = SubExpr |}
      B = Agg {| Fn = ArgMax; N = N "N3"; A = SubExpr |} |} |} |}
let Expr = Binary {| Fn = Add; A = ExtExpr; B = Trig {| Fn = Sin; A = ExtExpr |} |}
  
//SSAEval.compile Expr |> SSAEval.eval ctx |> Array.iter (printfn "%A")
// |> e.Eval ctx |> Array.iter (printf "%0.01f ") // (BinaryFn {| Fn = Add; A = SubExpr; B = SubExpr |})
//printfn ""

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
      // && not (x.Contains "2018-04-05")
      // && not (x.Contains "2018-04-03")
      // && not (x.Contains "2018-04-09")
      // && not (x.Contains "2018-04-06")
      // && not (x.Contains "2018-04-10")
      // && not (x.Contains "2018-04-04"))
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
      //if not <| Directory.Exists $"./charts/{ticker}" then Directory.CreateDirectory $"./charts/{ticker}" |> ignore
      // [|
      //   Chart.Line (timeOfTrade, price, Name="Prices")
      //   [|
      //     Chart.Line (times, avgPrices, Name="Avg Price")
      //     Chart.Line (times, bidAvgs, Name="Avg Bid")
      //     Chart.Line (times, askAvgs, Name="Avg Ask")
      //   |] |> Chart.combine
      //   Chart.Line (times, volumes, Name="Volume")
      //   Chart.Line (times, bidSizeSums, Name="Bid Size Sum")
      //   Chart.Line (times, bidSizeAvgs, Name="Bid Size Avg")
      //   Chart.Line (times, bidPriceDiff, Name="Bid Price Diff")
      //   Chart.Line (times, askSizeSums, Name="Ask Size Sum")
      //   Chart.Line (times, askSizeAvgs, Name="Ask Size Avg")
      //   Chart.Line (times, askPriceDiff, Name="Ask Price Diff")
      //   Chart.Line (times, spreadAvgs, Name="Spread")
      // |]
      // |> Chart.SingleStack (Pattern = StyleParam.LayoutGridPattern.Coupled)
      // |> Chart.withLayout (Layout.init (Width = 1600, Height = 1200))
      // |> Chart.saveHtml $"./charts/{ticker}/%02i{d.Year}-%02i{d.Month}-%02i{d.Day}.html"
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
      ()))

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

// open NextGen

// let l1 = genLevel1 [|"a"|]
//
// l1 |> Array.length |> printfn "%A"
//
// l1 |> nextGen |> Seq.length |> printfn "%A"

//nums ()
// |> PSeq.collect (Array.map (fun d -> (d.Ticker, d.Date), d))
// |> Map.ofSeq
// |> ignore
//|> printfn "%A"

//combinations 3 |> printfn "%A"

let refs = letters Expr.NumberOfRefs |> Array.map Ref.Ref

Expr.FreshRefs refs |> printfn "%A"
Expr.NumberOfRefs |> printfn "%A"

let ctx : SSAEval.Ctx =
  {
    Refs = Map.empty.Add(Ref.Ref "A", [||]).Add(Ref.Ref "B", [||]).Add(Ref.Ref "C", [||]).Add(Ref.Ref "D", [||])
    Consts = Map.empty.Add(Const.Const "A", 0f).Add(Const.Const "B", 0f).Add(Const.Const "C", 0f).Add(Const.Const "D", 0f)
    Fs = Map.empty.Add(F "A", 0f).Add(F "B", 0f).Add(F "C", 0f).Add(F "D", 0f)
    Ns = Map.empty.Add(N "A", 0).Add(N "B", 0).Add(N "C", 0).Add(N "D", 0)
  }
  
optimize ctx Expr