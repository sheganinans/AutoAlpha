module AutoAlphaLib.SSASetEval

open System
open System.Numerics.Tensors
open System.Runtime.CompilerServices

open ArrayUtils
open AutoAlphaLib.Ast
open AutoAlphaLib.SSAAst
open AutoAlphaLib.SSAEval


let ssa (asts : Ast []) : SSA =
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

let reorderLoads (prg : SSA) : SSA =
  let bankIdxs = prg |> Array.mapi (fun idx -> snd >> function | Bank bank -> Some {| Bank = bank; Idx = idx |} | _ -> None) |> Array.choose id
  let addrAndIdxs = prg |> Array.mapi (fun i (addr, _) -> {| Addr = addr; Idx = i |}) |> Array.filter (fun a -> a.Addr >= 0)
  let transposes = bankIdxs |> Array.map (fun b -> {| Bank = b.Idx; Addr = (addrAndIdxs |> Array.findBack (fun a -> b.Bank = a.Addr && b.Idx > a.Idx)).Idx |})
  for tx in transposes do
    if tx.Bank-1 = tx.Addr then () else
      let bank = prg[tx.Bank]
      for i=tx.Bank-1 downto tx.Addr+1 do prg[i+1] <- prg[i]
      prg[tx.Addr+1] <- bank
  prg

let pushOutputLoads (prg : SSA) : SSA =
  for i=0 to prg.Length-1 do
    let addr, expr = prg[i]
    match expr with
    | Bank bankIdx ->
      let mutable breaker = false
      let mutable j = i + 1
      while not breaker do
        if j >= prg.Length-1 then breaker <- true else
          let addr2, expr2 = prg[j]
          if addr2 = bankIdx then breaker <- true
          else prg[j] <- addr2, expr2.MapBank (fun x -> if x = bankIdx then addr else x)
          j <- j + 1
    | _ -> ()
  prg

let pushOutputConstants (prg : SSA) : SSA =
  let constIdxs =
    prg |> Array.mapi (fun idx -> function
      | _,Const _ | _,Ref _ as (addr, expr) -> Some {| Idx = idx; Addr = addr; Expr = expr |}
      | _ -> None)
    |> Array.choose id
  constIdxs |> Array.iter (fun c ->
    prg |> Array.iteri (fun i (addr, expr) ->
      match expr with
      | Bank _ when i > c.Idx -> prg[c.Idx] <- addr, c.Expr
      | _ -> ()))
  prg

let filterNoLongerReferencedOutput (prg : SSA) : SSA =
  prg
  |> Array.mapi (fun i (addr, _ as expr) ->
    let containsAddr =
      prg[i+1..] |> Array.map snd |> Array.exists (function
        | Ref _ | Const _ -> false
        | Bank b -> b = addr
        | UnaryFn  f -> f.A = addr
        | BinaryFn f -> f.A = addr || f.B = addr
        | Math2Fn  f -> f.A = addr || f.B = addr
        | AggFn    f -> f.A = addr
        | Agg2Fn   f -> f.A = addr || f.B = addr)
    {|
      Filter = addr < 0 || containsAddr //|| prg[i+1..] |> Array.map snd |> Array.contains (Bank addr) // || containsAddr
      Expr = expr
    |})
  |> Array.filter _.Filter
  |> Array.map _.Expr

let inlineLoad (prg : SSA) : SSA =
  let mutable ret = []
  for i=0 to prg.Length-2 do
    let x,y = prg[i], prg[i+1]
    match x, y with
    | (t1, Bank _), (_, Bank _) -> let t2, _ = ret[0] in if t1 <> t2 then printfn "0"; ret <- x :: ret
    | (t1, expr), (t2, Bank i) when t1 = i ->
      printfn "1"
      printfn $"t1: {t1}, t2: {t2}, i: {i}, expr: {expr}, ret: {ret}"
      ret <- (t2, expr) :: ret
    | (t1, Bank _), _ ->
      printfn "2"
      if ret.Length > 0
      then let t2, _ = ret[0] in if t1 <> t2 then printfn "3"; ret <- x :: ret
      else printfn "4"; ret <- x :: ret
    | _ -> printfn "5"; ret <- x :: ret
    if i = prg.Length-2 then ret <- y :: ret
  ret |> Array.ofList |> Array.rev

(*
(0, Const 0.6041147709f)
(1, Const -0.07611741871f)
(2, Agg2Fn { A = 0
             B = 1
             Fn = Distance
             N = 24u })
(-1, Bank 2)
*)

let compile (asts : Ast.Ast []) =
  let mutable breaker = false
  let mutable curr = ssa asts
  while not breaker do
    let next = curr |> step1 |> step2 |> step3
    if curr = next then breaker <- true
    curr <- next
  curr
  |> scopeAnalysis
  |> registerAlloc
  |> reorderLoads
  |> pushOutputLoads
  //|> pushOutputConstants
  //|> filterNoLongerReferencedOutput
  //|> inlineLoad
  

[<MethodImpl(MethodImplOptions.AggressiveInlining)>]
let eval (l : int) (ctx : Ctx) (prg : SSA) : float32 [] [] =
  let m = (prg |> Array.map fst |> Array.max) + 1
  let r = (prg |> Array.map fst |> Array.filter (fun x -> x < 0) |> Array.map abs |> Array.max)
  let mutable mem = Array.init m (fun _ -> Array.create l nanf)
  let mutable ret = Array.init r (fun _ -> Array.create l nanf)
  for t, x in prg do
    let dst = if t < 0 then ret[(abs t) - 1] else mem[t]
    match x with
    | Bank  i ->
      let src = if i < 0 then ret[(abs i) - 1] else mem[i]
      assert (t < 0)
      Buffer.BlockCopy (src, 0, dst, 0, l*4)
    | Ref   r ->
      let src = ctx.Refs |> Map.find r
      Buffer.BlockCopy (src, 0, dst, 0, l*4)
    | Const c -> Array.vectorWrite dst c
    | UnaryFn f ->
      let src = if f.A < 0 then ret[(abs f.A) - 1] else mem[f.A]
      match f.Fn with
      | Neg     -> TensorPrimitives.Negate  (src, dst)
      | Abs     -> TensorPrimitives.Abs     (src, dst)
      | NatLog  -> TensorPrimitives.Log     (src, dst)
      | Exp     -> TensorPrimitives.Exp     (src, dst)
      | Sigmoid -> TensorPrimitives.Sigmoid (src, dst)
      | SqRoot  -> for i=0 to l-1 do dst[i] <- sqrt (src[i])
      | Sq      -> for i=0 to l-1 do dst[i] <- src[i] * src[i]
      | Recip   -> for i=0 to l-1 do dst[i] <- 1f / src[i]
      | Sign    -> for i=0 to l-1 do dst[i] <- if src[i] > 0f then 1f else -1f
    | BinaryFn f ->
      let srcA = if f.A < 0 then ret[(abs f.A) - 1] else mem[f.A]
      let srcB = if f.B < 0 then ret[(abs f.B) - 1] else mem[f.B]
      match f.Fn with
      | Add -> TensorPrimitives.Add      (srcA, srcB, dst)
      | Sub -> TensorPrimitives.Subtract (srcA, srcB, dst)
      | Mul -> TensorPrimitives.Multiply (srcA, srcB, dst)
      | Div -> TensorPrimitives.Divide   (srcA, srcB, dst)
    | Math2Fn f ->
      let srcA = if f.A < 0 then ret[(abs f.A) - 1] else mem[f.A]
      let srcB = if f.B < 0 then ret[(abs f.B) - 1] else mem[f.B]
      match f.Fn with
      | AddMultiply -> TensorPrimitives.AddMultiply (srcA, srcB, f.F, dst)
      | MultiplyAdd -> TensorPrimitives.MultiplyAdd (srcA, srcB, f.F, dst)
    | AggFn f ->
      let n = int f.N
      let src = if f.A < 0 then ret[(abs f.A) - 1] else mem[f.A]
      match f.Fn with
      | Delay  -> for i=0 to l-1 do dst[i] <- if i < n   then nanf else          src[i-n]
      | Delta  -> for i=0 to l-1 do dst[i] <- if i < n   then nanf else src[i] - src[i-n]
      | Min    -> for i=0 to l-1 do dst[i] <- if i < n-1 then nanf else ArraySegmentUtils.min    (ArraySegment (src, i-(n-1), n))
      | Max    -> for i=0 to l-1 do dst[i] <- if i < n-1 then nanf else ArraySegmentUtils.max    (ArraySegment (src, i-(n-1), n))
      | ArgMin -> for i=0 to l-1 do dst[i] <- if i < n-1 then nanf else ArraySegmentUtils.argMin (ArraySegment (src, i-(n-1), n))
      | ArgMax -> for i=0 to l-1 do dst[i] <- if i < n-1 then nanf else ArraySegmentUtils.argMax (ArraySegment (src, i-(n-1), n))
      | Sum    -> for i=0 to l-1 do dst[i] <- if i < n-1 then nanf else TensorPrimitives.Sum     (ReadOnlySpan (src, i-(n-1), n))
      | Prd    -> for i=0 to l-1 do dst[i] <- if i < n-1 then nanf else TensorPrimitives.Product (ReadOnlySpan (src, i-(n-1), n))
      | MA     -> for i=0 to l-1 do dst[i] <- if i < n-1 then nanf else TensorPrimitives.Sum     (ReadOnlySpan (src, i-(n-1), n)) / float32 n
      | ExpMA ->
        let k = 2f / (float32 (n + 1))
        let mutable prev = 0f
        let mutable start = true
        for i=0 to l-1 do
          let v = src[i]
          dst[i] <- 
            if Single.IsNaN v then (if start then nanf else prev) else
              if start
              then start <- false; prev <- v; v
              else let v = (v * k) + (prev * (1f - k)) in prev <- v; v
      | Variance     -> for i=0 to l-1 do dst[i] <- if i < n-1 then nanf else ArraySegmentUtils.variance    (ArraySegment (src, i-(n-1), n))
      | Norm         -> for i=0 to l-1 do dst[i] <- if i < n-1 then nanf else TensorPrimitives.Norm         (ReadOnlySpan (src, i-(n-1), n))
      | SumOfSquares -> for i=0 to l-1 do dst[i] <- if i < n-1 then nanf else TensorPrimitives.SumOfSquares (ReadOnlySpan (src, i-(n-1), n))
    | Agg2Fn f ->
      let n = int f.N
      let srcA = if f.A < 0 then ret[(abs f.A) - 1] else mem[f.A]
      let srcB = if f.B < 0 then ret[(abs f.B) - 1] else mem[f.B]
      match f.Fn with
      | Covariance       -> for i=0 to l-1 do dst[i] <- if i < n-1 then nanf else ArraySegmentUtils.covariance          (ArraySegment (srcA, i-(n-1), n)) (ArraySegment (srcB, i-(n-1), n))
      | Correlation      -> for i=0 to l-1 do dst[i] <- if i < n-1 then nanf else ArraySegmentUtils.pearsons            (ArraySegment (srcA, i-(n-1), n)) (ArraySegment (srcB, i-(n-1), n))
      | CosineSimilarity -> for i=0 to l-1 do dst[i] <- if i < n-1 then nanf else TensorPrimitives.CosineSimilarity     (ReadOnlySpan (srcA, i-(n-1), n),  ReadOnlySpan (srcB, i-(n-1), n))
      | Distance         -> for i=0 to l-1 do dst[i] <- if i < n-1 then nanf else TensorPrimitives.Distance             (ReadOnlySpan (srcA, i-(n-1), n),  ReadOnlySpan (srcB, i-(n-1), n))
      | Dot              -> for i=0 to l-1 do dst[i] <- if i < n-1 then nanf else TensorPrimitives.Dot                  (ReadOnlySpan (srcA, i-(n-1), n),  ReadOnlySpan (srcB, i-(n-1), n))
      | ProdOfDiff       -> for i=0 to l-1 do dst[i] <- if i < n-1 then nanf else TensorPrimitives.ProductOfDifferences (ReadOnlySpan (srcA, i-(n-1), n),  ReadOnlySpan (srcB, i-(n-1), n))
      | ProdOfSums       -> for i=0 to l-1 do dst[i] <- if i < n-1 then nanf else TensorPrimitives.ProductOfSums        (ReadOnlySpan (srcA, i-(n-1), n),  ReadOnlySpan (srcB, i-(n-1), n))
  ret
