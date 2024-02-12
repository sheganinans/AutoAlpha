module AutoAlphaLib.SSAEval

open System

open System.Numerics.Tensors
open System.Runtime.CompilerServices

open ArrayUtils
open AutoAlphaLib.Ast
open AutoAlphaLib.SSAAst

let ssa (ast : Ast.Ast) : SSA =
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
  ret <- (-1, Bank (go ast)) :: ret
  ret |> Array.ofList |> Array.rev

let compile (ast : Ast.Ast) =
  let mutable breaker = false
  let mutable curr = ssa ast
  while not breaker do
    let next = curr |> step1 |> step2 |> step3
    if curr = next then breaker <- true
    curr <- next
  curr
  |> scopeAnalysis
  |> registerAlloc


type Ctx =
  {
    Refs : Map<string, float32 []>
  }

[<MethodImpl(MethodImplOptions.AggressiveInlining)>]
let eval (l : int) (ctx : Ctx) (prg : SSA) =
  let r = (prg |> Array.map fst |> Array.max) + 1
  //let l =  ctx.Refs |> Seq.head |> _.Value.Length
  let mutable mem = Array.init r (fun _ -> Array.create l nanf)
  let mutable ret = 0
  for t, x in prg do
    match x with
    | Bank  i -> ret <- i
    | Ref   r -> let vs = ctx.Refs |> Map.find r in Buffer.BlockCopy (vs, 0, mem[t], 0, l*4)
    | Const c -> Array.vectorWrite mem[t] c // System.Buffer.BlockCopy
    | UnaryFn f ->
      match f.Fn with
      | Neg     -> TensorPrimitives.Negate  (mem[f.A], mem[t])
      | Abs     -> TensorPrimitives.Abs     (mem[f.A], mem[t])
      | NatLog  -> TensorPrimitives.Log     (mem[f.A], mem[t])
      | Exp     -> TensorPrimitives.Exp     (mem[f.A], mem[t])
      | Sigmoid -> TensorPrimitives.Sigmoid (mem[f.A], mem[t])
      | SqRoot  -> for i=0 to l-1 do mem[t][i] <- sqrt (mem[f.A][i])
      | Sq      -> for i=0 to l-1 do mem[t][i] <- mem[f.A][i] * mem[f.A][i]
      | Recip   -> for i=0 to l-1 do mem[t][i] <- 1f / mem[f.A][i]
      | Sign    -> for i=0 to l-1 do mem[t][i] <- if mem[f.A][i] > 0f then 1f else -1f
    | BinaryFn f ->
      match f.Fn with
      | Add -> TensorPrimitives.Add      (mem[f.A], mem[f.B], mem[t])
      | Sub -> TensorPrimitives.Subtract (mem[f.A], mem[f.B], mem[t])
      | Mul -> TensorPrimitives.Multiply (mem[f.A], mem[f.B], mem[t])
      | Div -> TensorPrimitives.Divide   (mem[f.A], mem[f.B], mem[t])
    | Math2Fn f ->
      match f.Fn with
      | AddMultiply -> TensorPrimitives.AddMultiply (mem[f.A], mem[f.B], f.F, mem[t])
      | MultiplyAdd -> TensorPrimitives.MultiplyAdd (mem[f.A], mem[f.B], f.F, mem[t])
    | AggFn f ->
      let n = int f.N
      match f.Fn with
      | Delay  -> for i=0 to l-1 do mem[t][i] <- if i < n   then nanf else               mem[f.A][i-n]
      | Delta  -> for i=0 to l-1 do mem[t][i] <- if i < n   then nanf else mem[f.A][i] - mem[f.A][i-n]
      | Min    -> for i=0 to l-1 do mem[t][i] <- if i < n-1 then nanf else ArraySegmentUtils.min    (ArraySegment (mem[f.A], i-(n-1), n))
      | Max    -> for i=0 to l-1 do mem[t][i] <- if i < n-1 then nanf else ArraySegmentUtils.max    (ArraySegment (mem[f.A], i-(n-1), n))
      | ArgMin -> for i=0 to l-1 do mem[t][i] <- if i < n-1 then nanf else ArraySegmentUtils.argMin (ArraySegment (mem[f.A], i-(n-1), n))
      | ArgMax -> for i=0 to l-1 do mem[t][i] <- if i < n-1 then nanf else ArraySegmentUtils.argMax (ArraySegment (mem[f.A], i-(n-1), n))
      | Sum    -> for i=0 to l-1 do mem[t][i] <- if i < n-1 then nanf else TensorPrimitives.Sum     (ReadOnlySpan (mem[f.A], i-(n-1), n))
      | Prd    -> for i=0 to l-1 do mem[t][i] <- if i < n-1 then nanf else TensorPrimitives.Product (ReadOnlySpan (mem[f.A], i-(n-1), n))
      | MA     -> for i=0 to l-1 do mem[t][i] <- if i < n-1 then nanf else TensorPrimitives.Sum     (ReadOnlySpan (mem[f.A], i-(n-1), n)) / float32 n
      | ExpMA ->
        let k = 2f / (float32 (n + 1))
        let mutable prev = 0f
        let mutable start = true
        for i=0 to l-1 do
          let v = mem[f.A][i]
          mem[t][i] <- 
            if Single.IsNaN v then (if start then nanf else prev) else
              if start
              then start <- false; prev <- v; v
              else let v = (v * k) + (prev * (1f - k)) in prev <- v; v
      | Variance     -> for i=0 to l-1 do mem[t][i] <- if i < n-1 then nanf else ArraySegmentUtils.variance    (ArraySegment (mem[f.A], i-(n-1), n))
      | Norm         -> for i=0 to l-1 do mem[t][i] <- if i < n-1 then nanf else TensorPrimitives.Norm         (ReadOnlySpan (mem[f.A], i-(n-1), n))
      | SumOfSquares -> for i=0 to l-1 do mem[t][i] <- if i < n-1 then nanf else TensorPrimitives.SumOfSquares (ReadOnlySpan (mem[f.A], i-(n-1), n))
    | Agg2Fn f ->
      let n = int f.N
      match f.Fn with
      | Covariance       -> for i=0 to l-1 do mem[t][i] <- if i < n-1 then nanf else ArraySegmentUtils.covariance          (ArraySegment (mem[f.A], i-(n-1), n)) (ArraySegment (mem[f.B], i-(n-1), n))
      | Correlation      -> for i=0 to l-1 do mem[t][i] <- if i < n-1 then nanf else ArraySegmentUtils.pearsons            (ArraySegment (mem[f.A], i-(n-1), n)) (ArraySegment (mem[f.B], i-(n-1), n))
      | CosineSimilarity -> for i=0 to l-1 do mem[t][i] <- if i < n-1 then nanf else TensorPrimitives.CosineSimilarity     (ReadOnlySpan (mem[f.A], i-(n-1), n),  ReadOnlySpan (mem[f.B], i-(n-1), n))
      | Distance         -> for i=0 to l-1 do mem[t][i] <- if i < n-1 then nanf else TensorPrimitives.Distance             (ReadOnlySpan (mem[f.A], i-(n-1), n),  ReadOnlySpan (mem[f.B], i-(n-1), n))
      | Dot              -> for i=0 to l-1 do mem[t][i] <- if i < n-1 then nanf else TensorPrimitives.Dot                  (ReadOnlySpan (mem[f.A], i-(n-1), n),  ReadOnlySpan (mem[f.B], i-(n-1), n))
      | ProdOfDiff       -> for i=0 to l-1 do mem[t][i] <- if i < n-1 then nanf else TensorPrimitives.ProductOfDifferences (ReadOnlySpan (mem[f.A], i-(n-1), n),  ReadOnlySpan (mem[f.B], i-(n-1), n))
      | ProdOfSums       -> for i=0 to l-1 do mem[t][i] <- if i < n-1 then nanf else TensorPrimitives.ProductOfSums        (ReadOnlySpan (mem[f.A], i-(n-1), n),  ReadOnlySpan (mem[f.B], i-(n-1), n))
  mem[ret]


