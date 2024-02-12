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
  A = Unary {|
    Fn = Exp
    A = Binary {|
      Fn = Mul
      A = Agg {| Fn = Max; N = WIN; A = SubExpr |}
      B = Agg {| Fn = ArgMax; N = WIN; A = SubExpr |} |} |} |}
let Expr = Binary {| Fn = Add; A = ExtExpr; B = Unary {| Fn = Sigmoid; A = ExtExpr |} |}
  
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
    let   unaryFns = DUHelper.unionCases<  UnaryFn>() |> Array.ofSeq |> Array.map Gen.constant |> Gen.oneof
    let  binaryFns = DUHelper.unionCases< BinaryFn>() |> Array.ofSeq |> Array.map Gen.constant |> Gen.oneof
    let   math2Fns = DUHelper.unionCases<  Math2Fn>() |> Array.ofSeq |> Array.map Gen.constant |> Gen.oneof
    let     aggFns = DUHelper.unionCases<    AggFn>() |> Array.ofSeq |> Array.map Gen.constant |> Gen.oneof
    let    agg2Fns = DUHelper.unionCases<   Agg2Fn>() |> Array.ofSeq |> Array.map Gen.constant |> Gen.oneof
    let arbFloat =
      ArbMap.defaults
      |> ArbMap.generate<float32>
      |> Gen.filter (fun x -> not (Single.IsInfinity x || Single.IsNegativeInfinity x || Single.IsNaN x))
    let arbInt = Gen.choose (1, 50) |> Gen.map uint
    let arbStr = Gen.choose (1, 2)  |> Gen.map (fun x -> if x = 1 then "foo" else "bar")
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
          Gen.map2 (fun f a      ->   Unary {| Fn =  f;        A = a        |})   unaryFns                        (tree' (n-1))
          Gen.map3 (fun f a b    ->  Binary {| Fn =  f;        A = a; B = b |})  binaryFns          subtree       subtree
          Gen.map4 (fun fn f a b ->   Math2 {| Fn = fn; F = f; A = a; B = b |})   math2Fns arbFloat subtree       subtree
          Gen.map3 (fun f n a    ->     Agg {| Fn =  f; N = n; A = a        |})     aggFns arbInt   subtree
          Gen.map4 (fun f n a b  ->    Agg2 {| Fn =  f; N = n; A = a; B = b |})    agg2Fns arbInt   subtree       subtree
        ]
      | _ -> invalidArg "s" "Only positive arguments are allowed"
    Gen.sized tree' |> Arb.fromGen

type Fns =
  | UnaryFn of UnaryFn
  | BinaryFn of BinaryFn
  | Math2Fn of Math2Fn
  | AggFn of AggFn
  | Agg2Fn of Agg2Fn
  
let properties =
  testList "Ast Tests" [
    testPropertyWithConfig
      { FsCheckConfig.defaultConfig with endSize = 10; maxTest = 100; arbitrary = [typeof<AstGen>] }
      "Equality" <| fun (asts : Ast []) ->
        if asts.Length = 0 then () else
          let l = 500
          let foo = Array.init l (fun x -> if x = 50 then nanf else float32 <| cos (float x / 20.)) 
          let bar = Array.init l (fun x -> if x = 20 then nanf else float32 <| sin (float x / 20.)) 
          let ctx = Map.empty.Add("foo", foo).Add("bar", bar)
          let a = asts |> Array.map SSAEval.compile
          let b = asts |>        SSASetEval.compile
          let x = a |> Array.map (SSAEval.eval l {Refs = ctx})
          let y = b |> SSASetEval.eval l {Refs = ctx}
          let check x y = if Numerical.fuzzyEq x y then () else failtestf $"Results are not equal: {x} {y}"
          try
            (x,y) ||> Array.iter2 (fun x y -> (x,y) ||> Array.iter2 check)
          with err ->
            (x,y) ||> Array.iteri2 (fun i x y ->
              [
                Chart.Line ([|0..x.Length-1|], x, Name="ssa")
                Chart.Line ([|0..y.Length-1|], y, Name="ssa set")                
              ]
              |> Chart.combine
              |> Chart.withTitle $"{asts[i]}"
              |> Chart.saveHtml $"./{i}.html")
            raise err
          //   asts |> Array.iter (printfn "%A")
          //   printfn ""
            // File.WriteAllText
            //   ( $"./{i}.instr.txt"
            //   , $"""{asts |> Array.map (fun a -> $"{a}\n") |> String.Concat}{a |> Array.collect id |> Array.map (fun x -> $"{x}\n") |> String.Concat}{b |> Array.map (fun x -> $"{x}\n") |> String.Concat}"""
            //   )
            // File.WriteAllText
            //   ( $"./{i}.nums.txt"
            //   , $"""{((x, y) ||> Array.map2 (fun x y ->
            //       [|(x, y) ||> Array.map2 (fun x y -> $"%0.4f{x} %0.4f{y}\n") |> String.Concat; "\n"|] |> String.Concat)
            //      |> String.Concat)}"""
            //   )
            //i <- i + 1
  ]

Tests.runTestsWithCLIArgs [] [||] properties |> ignore

let mutable m : Map<Fns, int> = Map.empty

let test (x : Ast) =
  let LEN = 500
  let ns1 = Array.init LEN (fun x -> if x = 50 then nanf else float32 <| cos (float x / 20.)) 
  let ns2 = Array.init LEN (fun x -> if x = 50 then nanf else float32 <| sin (float x / 20.)) 
  let ctx = Map.empty.Add("foo", ns1).Add("bar",ns2)
  let a = SSAEval.eval LEN {Refs = ctx} (SSAEval.compile x)
  let b = SSASetEval.eval LEN {Refs = ctx} (SSASetEval.compile [|x|])

  if not (Directory.Exists "./charts") then Directory.CreateDirectory "./charts" |> ignore
  
  let mutable xs = []
  let mutable i = 0
  let res = (a, b[0]) ||> Array.fold2 (fun acc a b ->
    if not (Numerical.fuzzyEq a b) then xs <- i :: xs
    i <- i + 1
    acc && Numerical.fuzzyEq a b) true
  if not res then
    x.Iter (fun a ->
      match a with
      | Ref _ | Const _ -> ()
      | Unary   f -> m <- m |> Map.change (UnaryFn   f.Fn) (function None -> Some 1 | Some x -> Some (x + 1))
      | Binary  f -> m <- m |> Map.change (BinaryFn  f.Fn) (function None -> Some 1 | Some x -> Some (x + 1))
      | Math2   f -> m <- m |> Map.change (Math2Fn   f.Fn) (function None -> Some 1 | Some x -> Some (x + 1))
      | Agg     f -> m <- m |> Map.change (AggFn     f.Fn) (function None -> Some 1 | Some x -> Some (x + 1))
      | Agg2    f -> m <- m |> Map.change (Agg2Fn    f.Fn) (function None -> Some 1 | Some x -> Some (x + 1)))
    [
      Chart.Line ([|0..a.Length-1|], a, Name="ssa")
      Chart.Line ([|0..b[0].Length-1|], b[0], Name="ssa set")
      Chart.Point (xs, Array.create (i+1) 0f, Name="diff")
    ]
    |> Chart.combine
    |> Chart.withTitle $"{x}: {res}"
    |> Chart.saveHtml $"./charts/{x}.html"

let x13 = Unary {| Fn = UnaryFn.Neg; A = Ref "foo" |}
let x14 = Unary {| Fn = UnaryFn.Abs; A = Ref "foo" |}
let x15 = Unary {| Fn = UnaryFn.Recip; A = Ref "foo" |}
let x16 = Unary {| Fn = UnaryFn.NatLog; A = Ref "foo" |}
let x17 = Unary {| Fn = UnaryFn.Exp; A = Ref "foo" |}
let x18 = Unary {| Fn = UnaryFn.Sign; A = Ref "foo" |}
let x20 = Unary {| Fn = UnaryFn.Sigmoid; A = Ref "foo" |}

let x21 = Binary {| Fn = BinaryFn.Add; A = Ref "foo"; B = Ref "bar" |}
let x22 = Binary {| Fn = BinaryFn.Sub; A = Ref "foo"; B = Ref "bar" |}
let x23 = Binary {| Fn = BinaryFn.Mul; A = Ref "foo"; B = Ref "bar" |}
let x24 = Binary {| Fn = BinaryFn.Div; A = Ref "foo"; B = Ref "bar" |}

let f = 3f
let n = 28u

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
let x44 = Agg {| Fn = AggFn.Variance; N = n; A = Ref "foo" |}
let x45 = Agg {| Fn = AggFn.Norm; N = n; A = Ref "foo" |}
let x46 = Agg {| Fn = AggFn.SumOfSquares; N = n; A = Ref "foo" |}

let x47 = Agg2 {| Fn = Agg2Fn.Correlation; N = n; A = Ref "foo"; B = Ref "bar" |}
let x48 = Agg2 {| Fn = Agg2Fn.Covariance; N = n; A = Ref "foo"; B = Ref "bar" |}
let x49 = Agg2 {| Fn = Agg2Fn.CosineSimilarity; N = n; A = Ref "foo"; B = Ref "bar" |}
let x50 = Agg2 {| Fn = Agg2Fn.Distance; N = n; A = Ref "foo"; B = Ref "bar" |}
let x51 = Agg2 {| Fn = Agg2Fn.Dot; N = n; A = Ref "foo"; B = Ref "bar" |}
let x52 = Agg2 {| Fn = Agg2Fn.ProdOfDiff; N = n; A = Ref "foo"; B = Ref "bar" |}
let x53 = Agg2 {| Fn = Agg2Fn.ProdOfSums; N = n; A = Ref "foo"; B = Ref "bar" |}

let xs = [|
  x13;x14;x15;x16;x17;x18
  x20;x21;x22;x23;x24
  x32;x33;x34;x35;x36;x37;x38;x39
  x40;x41;x42;x43;x44;x45;x46;x47;x48;x49
  x50;x51;x52;x53
|]

//xs |> Array.iter test

//let x99 = Binary {| Fn = BinaryFn.Div; A = x44; B = x17 |}

//test x99

// NextGen.nextGen xs |> PSeq.iter test
//
// m
// |> Seq.sortByDescending _.Value
// |> Seq.iter (fun kv -> printfn $"{kv.Key}: {kv.Value}")

// let t = Agg {| Fn = AggFn.MA; N = 16u; A = x24 |}
//
// test t