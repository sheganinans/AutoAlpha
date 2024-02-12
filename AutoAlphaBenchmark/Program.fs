open BenchmarkDotNet.Attributes
open BenchmarkDotNet.Configs
open BenchmarkDotNet.Exporters

open AutoAlphaLib
open AutoAlphaLib.Ast

type MyConfig () as this =
  inherit ManualConfig ()
  do this.AddExporter [| RPlotExporter.Default; MarkdownExporter.GitHub |] |> ignore

let LEN = 15_000
let WIN = 1_000u

[<Config(typeof<MyConfig>)>]
type NestedBench () =
  static member val private Ctx : Map<string, float32 []> = Map.empty.Add ("foo", [|1f..float32 LEN|])
  static member val private SubExpr = Binary {| Fn = Add; A = Ref "foo"; B = Const 2f |}
  static member val private ExtExpr = Agg {|
    Fn = ArgMin
    N = WIN
    A = Unary {|
      Fn = Exp
      A = Binary {|
        Fn = Mul
        A = Agg {| Fn = Max; N = WIN; A = NestedBench.SubExpr |}
        B = Agg {| Fn = ArgMax; N = WIN; A = NestedBench.SubExpr |} |} |} |}
  static member val private Expr__ = Binary {| Fn = Add; A = NestedBench.ExtExpr; B = NestedBench.ExtExpr |}
  static member val private Expr_ = Binary {| Fn = Add; A = NestedBench.Expr__; B = NestedBench.Expr__ |}
  static member val private Expr = Binary {| Fn = Add; A = NestedBench.Expr_; B = NestedBench.Expr_ |}
  static member val private Exprs = Array.init 10 (fun _ -> NestedBench.Expr)
  static member val private RefEval = ReferenceEval.eval LEN NestedBench.Ctx 
  static member val private RunSSA = SSAEval.eval LEN {Refs = NestedBench.Ctx}
  static member val private RunSSASet = SSASetEval.eval LEN {Refs = NestedBench.Ctx}
  static member val private CtxIdx = NestedBench.Ctx.Keys |> Array.ofSeq
  [<Benchmark(Baseline=true)>] member this.ReferenceEval   () = for e in NestedBench.Exprs do NestedBench.RefEval e |> ignore
  [<Benchmark>]                member this.SSAEval         () = for e in NestedBench.Exprs do let ssa = SSAEval.compile e in NestedBench.RunSSA ssa |> ignore
  [<Benchmark>]                member this.SSASetEval      () = let e = SSASetEval.compile NestedBench.Exprs in NestedBench.RunSSASet e |> ignore


[<Config(typeof<MyConfig>)>]
type NestedBench2 () =
  static member val private Ctx : Map<string, float32 []> = Map.empty.Add ("foo", [|1f..float32 LEN|])
  static member val private SubExpr = Binary {| Fn = Add; A = Ref "foo"; B = Const 2f |}
  static member val private ExtExpr = Agg {|
    Fn = ArgMin
    N = WIN
    A = Unary {|
      Fn = Exp
      A = Binary {|
        Fn = Mul
        A = Agg {| Fn = Max; N = WIN; A = NestedBench2.SubExpr |}
        B = Agg {| Fn = ArgMax; N = WIN; A = NestedBench2.SubExpr |} |} |} |}
  static member val private Expr__ = Binary {| Fn = Add; A = NestedBench2.ExtExpr; B = NestedBench2.ExtExpr |}
  static member val private Expr_ = Binary {| Fn = Add; A = NestedBench2.Expr__; B = NestedBench2.Expr__ |}
  static member val private Expr = Binary {| Fn = Add; A = NestedBench2.Expr_; B = NestedBench2.Expr_ |}
  static member val private Exprs = Array.init 1000 (fun _ -> NestedBench2.Expr)
  static member val private RunSSA = SSAEval.eval LEN {Refs = NestedBench2.Ctx}
  static member val private RunSSASet = SSASetEval.eval LEN {Refs = NestedBench2.Ctx}
  static member val private CtxIdx = NestedBench2.Ctx.Keys |> Array.ofSeq
  [<Benchmark(Baseline=true)>] member this.SSAEval    () = for e in NestedBench2.Exprs do let ssa = SSAEval.compile e in NestedBench2.RunSSA ssa |> ignore
  [<Benchmark>]                member this.SSASetEval () = let e = SSASetEval.compile NestedBench2.Exprs in NestedBench2.RunSSASet e |> ignore



open System.Reflection
open BenchmarkDotNet.Running

[<EntryPoint>]
let main args =
  let assembly = Assembly.GetExecutingAssembly ()
  let switcher = BenchmarkSwitcher assembly
  switcher.Run args |> ignore
  0