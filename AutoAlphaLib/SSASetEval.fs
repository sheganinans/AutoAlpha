module AutoAlphaLib.SSASetEval

open AutoAlphaLib.Ast
open AutoAlphaLib.SSAAst


let ssaSet (asts : Ast []) : SSA =
  let mutable retNum = 1
  let mutable i = 0
  let mutable ret = []
  let rec go (x : Ast) : Bank =
    i <- i + 1
    let i = i
    ret <-
      ( i
      , match x with
        | Ast.Ref r -> Ref r
        | Ast.Const c ->  Const c
        |   Ast.Unary f ->   UnaryFn {| f with A = go f.A             |}
        |  Ast.Binary f ->  BinaryFn {| f with A = go f.A; B = go f.B |}
        |   Ast.Math2 f ->   Math2Fn {| f with A = go f.A; B = go f.B |}
        |     Ast.Agg f ->     AggFn {| f with A = go f.A             |}
        |    Ast.Agg2 f ->    Agg2Fn {| f with A = go f.A; B = go f.B |}
      ) :: ret
    i

  for ast in asts do
    ret <- (-retNum, Bank (go ast)) :: ret
    retNum <- retNum + 1

  ret |> Array.ofList |> Array.rev


let compileSet (asts : Ast.Ast []) =
  let mutable breaker = false
  let mutable curr = ssaSet asts
  while not breaker do
    let next = curr |> step1 |> step2 |> step3
    if curr = next then breaker <- true
    curr <- next
  curr
  |> scopeAnalysis
  |> registerAlloc