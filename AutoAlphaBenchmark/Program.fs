open BenchmarkDotNet.Attributes
open BenchmarkDotNet.Configs
open BenchmarkDotNet.Exporters

open AutoAlphaLib
open AutoAlphaLib.Ast

type MyConfig () as this =
  inherit ManualConfig ()
  do this.AddExporter [| RPlotExporter.Default; MarkdownExporter.GitHub |] |> ignore

let LEN = 15_000f
let WIN = 1_000

// [<Config(typeof<MyConfig>)>]
// type NestedBench () =
//   static member val private Ctx = Map.empty.Add ("foo", [|0f..LEN|])
//   static member val private SubExpr = Binary {| Fn = Add; A = Ref "foo"; B = Const 2f |}
//   static member val private ExtExpr = Agg {|
//     Fn = ArgMin
//     N = WIN
//     A = Trig {|
//       Fn = Sin
//       A = Binary {|
//         Fn = Mul
//         A = Agg {| Fn = Max; N = WIN; A = NestedBench.SubExpr |}
//         B = Agg {| Fn = ArgMax; N = WIN; A = NestedBench.SubExpr |} |} |} |}
//   static member val private Expr__ = Binary {| Fn = Add; A = NestedBench.ExtExpr; B = NestedBench.ExtExpr |}
//   static member val private Expr_ = Binary {| Fn = Add; A = NestedBench.Expr__; B = NestedBench.Expr__ |}
//   static member val private Expr = Binary {| Fn = Add; A = NestedBench.Expr_; B = NestedBench.Expr_ |}
//   static member val private RefEval = ReferenceEval.eval Map.empty NestedBench.Ctx 
//   static member val private SSARes : SSAEval.SSA = SSAEval.compile NestedBench.Expr
//   static member val private RunSSA = SSAEval.eval Map.empty NestedBench.Ctx
//   static member val private CtxIdx = NestedBench.Ctx.Keys |> Array.ofSeq
//   [<Benchmark(Baseline=true)>] member this.ReferenceEval   () = NestedBench.RefEval NestedBench.Expr |> ignore
//   [<Benchmark>]                member this.SSAEval         () = NestedBench.RunSSA  NestedBench.SSARes |> ignore


open System.Reflection
open BenchmarkDotNet.Running

[<EntryPoint>]
let main args =
  let assembly = Assembly.GetExecutingAssembly ()
  let switcher = BenchmarkSwitcher assembly
  switcher.Run args |> ignore
  0