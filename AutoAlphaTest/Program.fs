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

//c |> Array.iter (printfn "%A")

let ctx : SSAEval.Ctx =
  {
    Refs = Map.empty
             .Add("A", Array.init 300 (fun i -> float32 <| sin (float i / 20.)))
             .Add("B", Array.init 300 (fun i -> float32 <| cos (float i / 20.)))
  }

//let res = SSAEval.eval ctx c

// Chart.Line ([|1..300|], res)
// |> Chart.saveHtml "test.html"

//evolve ()


type AstGen () =
  static member Ast () : Arbitrary<Ast> =
    let    trigFns = DUHelper.unionCases<   TrigFn>() |> Array.ofSeq |> Array.map Gen.constant |> Gen.oneof
    let   unaryFns = DUHelper.unionCases<  UnaryFn>() |> Array.ofSeq |> Array.map Gen.constant |> Gen.oneof
    let  binaryFns = DUHelper.unionCases< BinaryFn>() |> Array.ofSeq |> Array.map Gen.constant |> Gen.oneof
    let logicalFns = DUHelper.unionCases<LogicalFn>() |> Array.ofSeq |> Array.map Gen.constant |> Gen.oneof
    let    mathFns = DUHelper.unionCases<   MathFn>() |> Array.ofSeq |> Array.map Gen.constant |> Gen.oneof
    let   math2Fns = DUHelper.unionCases<  Math2Fn>() |> Array.ofSeq |> Array.map Gen.constant |> Gen.oneof
    let     aggFns = DUHelper.unionCases<    AggFn>() |> Array.ofSeq |> Array.map Gen.constant |> Gen.oneof
    let    agg2Fns = DUHelper.unionCases<   Agg2Fn>() |> Array.ofSeq |> Array.map Gen.constant |> Gen.oneof
    let arbFloat =
      ArbMap.defaults
      |> ArbMap.generate<float32>
      |> Gen.filter (fun x -> not (Single.IsInfinity x || Single.IsNegativeInfinity x || Single.IsNaN x))
    let arbInt = Gen.choose (1, 50) |> Gen.map uint
    let arbStr = Gen.choose (1,2) |> Gen.map (fun x -> if x = 1 then "foo" else "bar")
    let rec tree' s = 
      match s with
      | 0 ->
        Gen.oneof [
          arbStr   |> Gen.map Ref
          arbFloat |> Gen.map Const ]
      | n when n  > 0 -> 
        Gen.oneof [
          tree' 0
          let subtree = tree' (n / 2)
          Gen.map2 (fun f a      ->    Trig {| Fn =  f;        A = a        |})    trigFns                        (tree' (n-1))
          Gen.map2 (fun f a      ->   Unary {| Fn =  f;        A = a        |})   unaryFns                        (tree' (n-1))
          Gen.map3 (fun f a b    ->  Binary {| Fn =  f;        A = a; B = b |})  binaryFns          subtree       subtree
          Gen.map3 (fun f a b    -> Logical {| Fn =  f;        A = a; B = b |}) logicalFns          subtree       subtree
          Gen.map3 (fun fn f a   ->    Math {| Fn = fn; F = f; A = a        |})    mathFns arbFloat (tree' (n-1))
          Gen.map4 (fun fn f a b ->   Math2 {| Fn = fn; F = f; A = a; B = b |})   math2Fns arbFloat subtree       subtree
          Gen.map3 (fun f n a    ->     Agg {| Fn =  f; N = n; A = a        |})     aggFns arbInt   subtree
          Gen.map4 (fun f n a b  ->    Agg2 {| Fn =  f; N = n; A = a; B = b |})    agg2Fns arbInt   subtree       subtree
        ]
      | _ -> invalidArg "s" "Only positive arguments are allowed"
    Gen.sized tree' |> Arb.fromGen

type Fns =
  | TrigFn of TrigFn
  | UnaryFn of UnaryFn
  | BinaryFn of BinaryFn
  | LogicalFn of LogicalFn
  | MathFn of MathFn
  | Math2Fn of Math2Fn
  | AggFn of AggFn
  | Agg2Fn of Agg2Fn
  
let properties =
  testList "Ast Tests" [
    testPropertyWithConfig
      { FsCheckConfig.defaultConfig with endSize = 10; maxTest = 100; arbitrary = [typeof<AstGen>] }
      "Equality" <| fun (ast : Ast) ->
        printfn $"trying: {ast}"
        let l = 500
        let foo = Array.init l (fun x -> if x = 50 then nanf else float32 <| cos (float x / 20.)) 
        let bar = Array.init l (fun x -> if x = 20 then nanf else float32 <| sin (float x / 20.)) 
        let ctx = Map.empty.Add("foo", foo).Add("bar", bar)
        let x = ReferenceEval.eval l         ctx                   ast
        let z =       SSAEval.eval l {Refs = ctx} (SSAEval.compile ast)
        if foo.Length <> x.Length then failtestf $"wrong output length: {foo.Length} {x.Length}"
        if   x.Length <> z.Length then failwithf $"wrong output length: {x.Length} {z.Length}"
        let check x y =
          if Single.IsNaN x && Single.IsNaN y then ()
          else
            if Numerical.fuzzyEq x y then ()
            else failtestf $"Results are not equal: {x} {y}"
        try (x, z) ||> Array.iter2 check
        with err ->
          if not <| Directory.Exists $"./{ast}" then Directory.CreateDirectory $"./{ast}" |> ignore
          ast.Iter (fun a ->
            let x = ReferenceEval.eval l         ctx                   a
            let z =       SSAEval.eval l {Refs = ctx} (SSAEval.compile a)
            [
              Chart.Line ([|0..x.Length-1|], x, Name="reference")
              Chart.Line ([|0..z.Length-1|], z, Name="ssa")
            ]
            |> Chart.combine
            |> Chart.withTitle $"{(x, z) ||> Array.fold2 (fun acc a b -> acc && Numerical.fuzzyEq a b) true}"
            |> Chart.saveHtml $"./{ast}/{a}.err.html")
          printfn $"fail: {ast}"
          //raise err
  ]

//Tests.runTestsWithCLIArgs [] [||] properties |> ignore

let mutable m : Map<Fns, int> = Map.empty

let test (x : Ast) =
  let LEN = 500
  let ns1 = Array.init LEN (fun x -> if x = 50 then nanf else float32 <| cos (float x / 20.)) 
  let ns2 = Array.init LEN (fun x -> if x = 50 then nanf else float32 <| sin (float x / 20.)) 
  let ctx = Map.empty.Add("foo", ns1).Add("bar",ns2)
  let a = ReferenceEval.eval LEN         ctx  x
  let b =       SSAEval.eval LEN {Refs = ctx} (SSAEval.compile x)

  if not (Directory.Exists "./charts") then Directory.CreateDirectory "./charts" |> ignore
  
  let mutable xs = []
  let mutable i = 0
  let res = (a, b) ||> Array.fold2 (fun acc a b ->
    if not (Numerical.fuzzyEq a b) then xs <- i :: xs
    i <- i + 1
    acc && Numerical.fuzzyEq a b) true
  if not res then
    x.Iter (fun a ->
      match a with
      | Ref _ | Const _ -> ()
      | Trig f -> m <- m |> Map.change (TrigFn f.Fn) (function None -> Some 1 | Some x -> Some (x + 1))
      | Unary f -> m <- m |> Map.change (UnaryFn f.Fn) (function None -> Some 1 | Some x -> Some (x + 1))
      | Binary f -> m <- m |> Map.change (BinaryFn f.Fn) (function None -> Some 1 | Some x -> Some (x + 1))
      | Logical f -> m <- m |> Map.change (LogicalFn f.Fn) (function None -> Some 1 | Some x -> Some (x + 1))
      | Math f -> m <- m |> Map.change (MathFn f.Fn) (function None -> Some 1 | Some x -> Some (x + 1))
      | Math2 f -> m <- m |> Map.change (Math2Fn f.Fn) (function None -> Some 1 | Some x -> Some (x + 1))
      | Agg f -> m <- m |> Map.change (AggFn f.Fn) (function None -> Some 1 | Some x -> Some (x + 1))
      | Agg2 f -> m <- m |> Map.change (Agg2Fn f.Fn) (function None -> Some 1 | Some x -> Some (x + 1)))
    [
      Chart.Line ([|0..a.Length-1|], a, Name="reference")
      Chart.Line ([|0..b.Length-1|], b, Name="ssa")
      Chart.Point (xs, Array.create (i+1) 0f, Name="diff")
    ]
    |> Chart.combine
    |> Chart.withTitle $"{x}: {res}"
    |> Chart.saveHtml $"./charts/{x}.html"

let x1 = Trig {| Fn = TrigFn.Sin; A = Ref "foo" |}
let x2 = Trig {| Fn = TrigFn.Cos; A = Ref "foo" |}
let x3 = Trig {| Fn = TrigFn.Tan; A = Ref "foo" |}
let x4 = Trig {| Fn = TrigFn.Sinh; A = Ref "foo" |}
let x5 = Trig {| Fn = TrigFn.Cosh; A = Ref "foo" |}
let x6 = Trig {| Fn = TrigFn.Tanh; A = Ref "foo" |}
let x7 = Trig {| Fn = TrigFn.ASin; A = Ref "foo" |}
let x8 = Trig {| Fn = TrigFn.ASinh; A = Ref "foo" |}
let x9 = Trig {| Fn = TrigFn.ACos; A = Ref "foo" |}
let x10 = Trig {| Fn = TrigFn.ACosh; A = Ref "foo" |}
let x11 = Trig {| Fn = TrigFn.ATan; A = Ref "foo" |}
let x12 = Trig {| Fn = TrigFn.ATanh; A = Ref "foo" |}

let x13 = Unary {| Fn = UnaryFn.Neg; A = Ref "foo" |}
let x14 = Unary {| Fn = UnaryFn.Abs; A = Ref "foo" |}
let x15 = Unary {| Fn = UnaryFn.Recip; A = Ref "foo" |}
let x16 = Unary {| Fn = UnaryFn.NatLog; A = Ref "foo" |}
let x17 = Unary {| Fn = UnaryFn.Exp; A = Ref "foo" |}
let x18 = Unary {| Fn = UnaryFn.Sign; A = Ref "foo" |}
let x19 = Unary {| Fn = UnaryFn.Log2; A = Ref "foo" |}
let x20 = Unary {| Fn = UnaryFn.Sigmoid; A = Ref "foo" |}

let x21 = Binary {| Fn = BinaryFn.Add; A = Ref "foo"; B = Ref "bar" |}
let x22 = Binary {| Fn = BinaryFn.Sub; A = Ref "foo"; B = Ref "bar" |}
let x23 = Binary {| Fn = BinaryFn.Mul; A = Ref "foo"; B = Ref "bar" |}
let x24 = Binary {| Fn = BinaryFn.Div; A = Ref "foo"; B = Ref "bar" |}

let x25 = Logical {| Fn = LogicalFn.Eq; A = Ref "foo"; B = Ref "bar" |}
let x26 = Logical {| Fn = LogicalFn.Gt; A = Ref "foo"; B = Ref "bar" |}
let x27 = Logical {| Fn = LogicalFn.Or; A = Ref "foo"; B = Ref "bar" |}
let x28 = Logical {| Fn = LogicalFn.And; A = Ref "foo"; B = Ref "bar" |}

let f = 3f
let n = 28u

let x29 = Math {| Fn = MathFn.Log; F = f; A = Ref "foo" |}
let x30 = Math {| Fn = MathFn.Pow; F = f; A = Ref "foo" |}
let x31 = Math {| Fn = MathFn.Root; F = f; A = Ref "foo" |}

let x32 = Math2 {| Fn = Math2Fn.AddMultiply; F = f; A = Ref "foo"; B = Ref "bar" |}
let x33 = Math2 {| Fn = Math2Fn.MultiplyAdd; F = f; A = Ref "foo"; B = Ref "bar" |}

let x34 = Agg {| Fn = AggFn.Delay; N = n; A = Ref "foo" |}
let x35 = Agg {| Fn = AggFn.Delta; N = n; A = Ref "foo" |}
let x36 = Agg {| Fn = AggFn.Min; N = n; A = Ref "foo" |}
let x37 = Agg {| Fn = AggFn.Max; N = n; A = Ref "foo" |}
let x38 = Agg {| Fn = AggFn.ArgMin; N = n; A = Ref "foo" |}
let x39 = Agg {| Fn = AggFn.ArgMax; N = n; A = Ref "foo" |}
let x40 = Agg {| Fn = AggFn.Sum; N = n; A = Ref "foo" |}
let x41 = Agg {| Fn = AggFn.Prd; N = n; A = Ref "foo" |}
let x42 = Agg {| Fn = AggFn.MA; N = n; A = Ref "foo" |}
let x43 = Agg {| Fn = AggFn.ExpMA; N = n; A = Ref "foo" |}
let x44 = Agg {| Fn = AggFn.GeomMA; N = n; A = Ref "foo" |}
let x45 = Agg {| Fn = AggFn.HarmMA; N = n; A = Ref "foo" |}
let x46 = Agg {| Fn = AggFn.Variance; N = n; A = Ref "foo" |}
let x47 = Agg {| Fn = AggFn.Norm; N = n; A = Ref "foo" |}
let x48 = Agg {| Fn = AggFn.SumOfSquares; N = n; A = Ref "foo" |}

let x49 = Agg2 {| Fn = Agg2Fn.Correlation; N = n; A = Ref "foo"; B = Ref "bar" |}
let x50 = Agg2 {| Fn = Agg2Fn.Covariance; N = n; A = Ref "foo"; B = Ref "bar" |}
let x51 = Agg2 {| Fn = Agg2Fn.CosineSimilarity; N = n; A = Ref "foo"; B = Ref "bar" |}
let x52 = Agg2 {| Fn = Agg2Fn.Distance; N = n; A = Ref "foo"; B = Ref "bar" |}
let x53 = Agg2 {| Fn = Agg2Fn.Dot; N = n; A = Ref "foo"; B = Ref "bar" |}
let x54 = Agg2 {| Fn = Agg2Fn.ProdOfDiff; N = n; A = Ref "foo"; B = Ref "bar" |}
let x55 = Agg2 {| Fn = Agg2Fn.ProdOfSums; N = n; A = Ref "foo"; B = Ref "bar" |}

let xs = [|
  x1;x2;x3;x4;x5;x6;x7;x8;x9
  x10;x11;x12;x13;x14;x15;x16;x17;x18;x19
  x20;x21;x22;x23;x24;x25;x26;x27;x28;x29
  x30;x31;x32;x33;x34;x35;x36;x37;x38;x39
  x40;x41;x42;x43;x44;x45;x46;x47;x48;x49
  x50;x51;x52;x53;x54;x55
|]

//xs |> Array.iter test

//let x99 = Binary {| Fn = BinaryFn.Div; A = x44; B = x17 |}

//test x99

NextGen.nextGen xs |> PSeq.iter test

m
|> Seq.sortByDescending _.Value
|> Seq.iter (fun kv -> printfn $"{kv.Key}: {kv.Value}")

// let t = Agg {| Fn = AggFn.MA; N = 16u; A = x24 |}
//
// test t