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
  File.ReadAllBytes "./data.smoosh" |> dec
  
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
  let m = (prog |> Array.map fst |> Array.max) + 1
  let r = (prog |> Array.map fst |> Array.filter (fun x -> x < 0) |> Array.map abs |> Array.max)
  printfn $"l: {prog.Length}, m: {m}, r: {r}"
  
  File.WriteAllText ("./prog.txt", $"""{prog |> Array.map (fun (a, b) -> $"{a} <- {b}") |> String.concat "\n"}""")
  printfn "start!"
  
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
      if vs.Length < 100 then None else Some {| Key = k; Value = vs; Avg = vs |> Array.average |})
    |> PSeq.choose id
    |> PSeq.filter (fun x -> abs x.Avg > 0.1f)
  
  // res
  // |> PSeq.groupBy (_.Key >> snd)
  // |> PSeq.map (fun (k, v) -> k, v |> Seq.map (_.Avg >> abs) |> Seq.average)
  // |> Seq.sortByDescending snd
  // |> Seq.iter (fun (k, v) -> printfn $"{k}: {v}")
  
  res
  |> PSeq.iter (fun x ->
    let ast, i = x.Key
    Chart.Histogram x.Value
    |> Chart.withTitle $"{i}s"
    |> Chart.saveHtml $"./train_charts/%0.5f{x.Avg}-{i}-{ast}.html")

//eval_stats ()


open AutoAlphaLib.Ast

let WIN = 200u

let SubExpr = Binary {| Fn = Add; A = Ref "foo"; B = Const 2f |}
let EE = Agg {| Fn = Max; N = WIN; A = SubExpr |}
let EE2 = Agg {| Fn = ArgMax; N = WIN; A = SubExpr |}

open AutoAlphaLib.SSASetEval

//[| EE; EE2 |] |> compile |> Array.iter (printfn "%A")

let ExtExpr = Agg {|
 Fn = ArgMin
 N = WIN
 A = Unary {|
   Fn = UnaryFn.Exp
   A = Binary {|
     Fn = Mul
     A = Agg {| Fn = Max; N = WIN; A = SubExpr |}
     B = Agg {| Fn = ArgMax; N = WIN; A = SubExpr |} |} |} |}
let Expr__ = Binary {| Fn = Add; A = ExtExpr; B = ExtExpr |}
let Expr_ = Binary {| Fn = Mul; A = Expr__; B = Expr__ |}
let Expr = Binary {| Fn = Sub; A = Expr_; B = Expr_ |}

//open AutoAlphaLib.SSAAst

//[| Expr; Expr |] |> compile |> Array.iter (printfn "%A")

//(AddMultiply 3.2551672
//  (Sub
//    (Variance 2 (-2.1789749))
//    (CosineSimilarity 49 (foo) (-3.340982)))
//  (Max 38
//    (Prd 11 (-0.68927914))))

// let e1 = Agg {| Fn = Prd; N = 11u; A = Const -0.68927914f |}
// let e2 = Agg {| Fn = Max; N = 38u; A = e1 |}
// let e3 = Agg2 {| Fn = CosineSimilarity; N = 49u; A = Ref "foo"; B = Const -3.340982f |}
// let e4 = Agg {| Fn = Variance; N = 2u; A = Const -2.1789749f |}
// let e5 = Binary {| Fn = Sub; A = e4; B = e3 |}
// let e6 = Math2 {| Fn = AddMultiply; F = 3.2551672f; A = e5; B = e2 |}

// (AddMultiply -0.98822415 (Sq (Covariance 24 (3.2902143) (foo))) (-0.65077513))

// let e1 = Agg2 {| Fn = Covariance; N = 24u; A = Const 3.2902143f; B = Ref "foo" |}
// let e2 = Unary {| Fn = Sq; A = e1 |}
// let e3 = Math2 {| Fn = AddMultiply; F = -0.98822415f; A = e2; B = Const -0.65077513f |}

(*
(-1.1679019)
(0.28098541)
*)

//let e1 = Const -1.1679019f
// let e2 = Const 0.28098541f

(*
(Mul (Sq (foo)) (1.0834846))
*)

// let e2 = Unary {| Fn = Sq; A = Ref "foo" |}
// let e3 = Binary {| Fn = Mul; A = e2; B = Const 1.0834846f |}

// (AddMultiply 1.4005387 (Exp (0.0860113)) (Variance 20 (foo)))

let e1 = Agg {| Fn = Variance; N = 20u; A = Ref "foo" |}
let e2 = Unary {| Fn = Exp; A = Const 0.0860113f |}
let e3 = Math2 {| Fn = AddMultiply; F = 1.4005387f; A = e2; B = e1 |}

let ee =
  [|
    // Ref "bar"; Unary {| A = Ref "foo"
    //                     Fn = Abs |}
    // Ref "bar"; Ref "foo"
    // // Ref "bar"
    // // Ref "bar"
    // // Binary {| A = Ref "bar"
    // //           B = Ref "bar"
    // //           Fn = Add |}
    // // Agg {| A = Binary {| A = Const 1.941733122f
    // //                      B = Ref "bar"
    // //                      Fn = Add |}
    // //        Fn = Norm
    // //        N = 8u |}
    // // Agg2 {| A = Const 0.7484417558f
    // //         B = Ref "foo"
    // //         Fn = Distance
    // //         N = 28u |}
    // Ref "bar"
    // Ref "bar"
    Agg2 {| A = Const 0.6041147709f
            B = Const -0.07611741871f
            Fn = Distance
            N = 24u |}
  |]



let ctx : Ctx = {Refs = Map.empty.Add("foo", [|1f..100f|]).Add("bar", [|1f..100f|])}

let x = compile ee
x |> Array.iter (printfn "%A")
// let res = eval 100 ctx x
// res |> Array.iter (Array.iter (printfn "%f "))
// let y = ee |> Array.map SSAEval.compile
// let a = eval 100 ctx x
// let b = y |> Array.map (SSAEval.eval 100 ctx)
// // if not ((a, b) ||> Array.fold2 (fun acc a b -> acc && (a, b) ||> Array.fold2 (fun acc a b -> acc && Numerical.fuzzyEq a b) true) true)
// // then
// let mutable i = 0
// (a, b) ||> Array.iter2 (fun a b ->
//   i <- i + 1
//   (a, b) ||> Array.iter2 (fun a b -> printf $"%0.4f{a} %0.4f{b} ")
//   printfn ""
//   [
//     Chart.Line ([|1f..1000f|], a, Name="ssa set")
//     Chart.Line ([|1f..1000f|], b, Name="ssa")
//   ]
//   |> Chart.combine
//   |> Chart.withTitle $"{(a,b) ||> Array.fold2 (fun acc a b -> acc && acc && Numerical.fuzzyEq a b) true} {i}"
//   |> Chart.saveHtml $"./{i}.html")

// let foo = [|0f..99f|]
//
// let mutable acc : float32 [] [] = [|foo;[||]|]
// for i in [0..2] do acc[0][i] <- float32 ((i+10)*100)
// acc |> Array.iteri (fun i xs -> printfn $"{i}"; xs |> Array.iter (fun x -> printf $"{x} "); printfn "")
// printfn ""
// acc[1] <- [|4f;5f;6f|]
// acc |> Array.iteri (fun i xs -> printfn $"{i}"; xs |> Array.iter (fun x -> printf $"{x} "); printfn "")
// printfn ""
// foo |> Array.iter (fun x -> printf $"{x} "); printfn ""
//
