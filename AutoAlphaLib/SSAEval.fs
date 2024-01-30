module AutoAlphaLib.SSAEval

open System

open System.Collections.Generic
open System.Numerics
open System.Numerics.Tensors
open System.Runtime.CompilerServices
open AutoAlphaLib.Ast

type Bank = int

type SSAAst =
  | Bank  of Bank
  | Ref   of string
  | Const of float32
  | TrigFn    of {| Fn :    TrigFn;              A : Bank           |}
  | UnaryFn   of {| Fn :   UnaryFn;              A : Bank           |}
  | BinaryFn  of {| Fn :  BinaryFn;              A : Bank; B : Bank |}
  | LogicalFn of {| Fn : LogicalFn;              A : Bank; B : Bank |}
  | MathFn    of {| Fn :    MathFn; F : float32; A : Bank           |}
  | Math2Fn   of {| Fn:    Math2Fn; F : float32; A : Bank; B : Bank |}
  | AggFn     of {| Fn :     AggFn; N :  uint32; A : Bank           |}
  | Agg2Fn    of {| Fn :    Agg2Fn; N :  uint32; A : Bank; B : Bank |}

  member this.Banks : Bank Set =
    match this with
    | Bank b -> Set.singleton b
    | Ref _ | Const _ -> Set.empty
    |    TrigFn f -> f.A |> Set.singleton
    |   UnaryFn f -> f.A |> Set.singleton
    |  BinaryFn f -> [|f.A; f.B|] |> Set.ofArray
    | LogicalFn f -> [|f.A; f.B|] |> Set.ofArray
    |    MathFn f -> f.A |> Set.singleton
    |   Math2Fn f -> [|f.A; f.B|] |> Set.ofArray
    |     AggFn f -> f.A |> Set.singleton
    |    Agg2Fn f -> [|f.A; f.B|] |> Set.ofArray
  
  member this.MapBank (fn : Bank -> Bank) : SSAAst =
    match this with
    | Ref r -> Ref r
    | Const c -> Const c
    | Bank b -> Bank (fn b)
    |    TrigFn f ->    TrigFn {| f with A = fn f.A |}
    |   UnaryFn f ->   UnaryFn {| f with A = fn f.A |}
    |  BinaryFn f ->  BinaryFn {| f with A = fn f.A; B = fn f.B |}
    | LogicalFn f -> LogicalFn {| f with A = fn f.A; B = fn f.B |}
    |    MathFn f ->    MathFn {| f with A = fn f.A |}
    |   Math2Fn f ->   Math2Fn {| f with A = fn f.A; B = fn f.B |}
    |     AggFn f ->     AggFn {| f with A = fn f.A |}
    |    Agg2Fn f ->    Agg2Fn {| f with A = fn f.A; B = fn f.B |}

type SSANode = Bank * SSAAst

type SSA = SSANode []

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
        |    Ast.Trig f ->    TrigFn {| f with A = go f.A             |}
        |   Ast.Unary f ->   UnaryFn {| f with A = go f.A             |}
        |  Ast.Binary f ->  BinaryFn {| f with A = go f.A; B = go f.B |}
        | Ast.Logical f -> LogicalFn {| f with A = go f.A; B = go f.B |}
        |    Ast.Math f ->    MathFn {| f with A = go f.A             |}
        |   Ast.Math2 f ->   Math2Fn {| f with A = go f.A; B = go f.B |}
        |     Ast.Agg f ->     AggFn {| f with A = go f.A             |}
        |    Ast.Agg2 f ->    Agg2Fn {| f with A = go f.A; B = go f.B |}
      ) :: ret
    i
  ret <- (-1, Bank (go ast)) :: ret
  ret |> Array.ofList |> Array.rev

let step1 (xs : SSA) : SSA =
  xs |> Array.fold
    (fun (acc, m) (c, x) ->
      match m |> Map.tryFind x with
      | None -> ((c, x) :: acc, m.Add (x, c))
      | Some cx -> ((c, Bank cx) :: acc, m))
    ([], Map.empty)
  |> fst
  |> Array.ofList
  |> Array.rev

let step2 (xs : SSA) : SSA =
  let m =
    xs
    |> Array.map (function | c, Bank x -> Some (c, x) | _ -> None)
    |> Array.choose id
    |> Map.ofArray
  let rec subst (r : Bank) : Bank = match m |> Map.tryFind r with | Some s -> s | None -> r
  xs |> Array.map (fun (c, x) -> c, x.MapBank subst)

let step3 (xs : SSA) : SSA =
  let referenced = xs |> Array.map (fun x -> (snd x).Banks) |> Set.unionMany
  xs |> Array.filter (fun (c, _) -> c = -1 || referenced.Contains c) 

type UsageNode =
  | ScopeEnd of Bank
  | Assignment of SSANode

type Usage = UsageNode []

let contains (r : Bank) (xs : Bank Set []) : bool =
  let mutable ret = false
  let mutable i = 0
  let mutable breaker = false
  while not breaker do
    if xs.Length = 0 then breaker <- true else
      if       i = xs.Length - 1 then breaker <- true
      if xs[i] |> Set.contains r then breaker <- true; ret <- true
      i <- i + 1
  ret
  
let scopeAnalysis (ssa : SSA) : Usage =
  let banks = ssa |> Array.map (fun x -> (snd x).Banks)
  ([|0..ssa.Length-1|], ssa)
  ||> Array.fold2
    (fun (live : Bank Set, acc) i (c,x) ->
      let dead =
        live
        |> Set.map (fun l -> if banks[i+1..banks.Length-1] |> contains l then None else Some l)
        |> Seq.choose id
        |> Set.ofSeq
      ( c |> live.Add |> Set.filter (not << dead.Contains)
      , (dead |> Set.toList |> List.map UsageNode.ScopeEnd) @ UsageNode.Assignment (c,x) :: acc
      ))
    (Set.empty, [])
  |> snd  
  |> Array.ofList
  |> Array.rev

let registerAlloc (us : Usage) : SSA =
  let mutable maxBanks = 0
  let mutable liveBanks : Map<int, Bank> = Map.empty
  
  let getBank (b : Bank) = liveBanks |> Map.findKey (fun _ v -> v = b)  
  let remBank (b : Bank) = liveBanks <- liveBanks |> Map.filter (fun _ v -> v <> b)
  
  let nextBank (b : Bank) : int =
    if liveBanks.Count = maxBanks then  
      liveBanks <- liveBanks.Add (maxBanks, b)
      maxBanks <- maxBanks + 1
      maxBanks - 1
    else
      let i = ([|0..maxBanks-1|] |> Array.filter (not << liveBanks.Keys.Contains))[0]
      liveBanks <- liveBanks.Add (i, b)
      i
  
  us
  |> Array.fold
    (fun acc x ->
      match x with
      | ScopeEnd c -> remBank c; acc
      | Assignment (c, x) ->
        let banks = x.Banks |> Set.map (fun r -> r, getBank r) |> Map.ofSeq
        ((if c = -1 then -1 else nextBank c), x.MapBank (fun b -> banks[b])) :: acc)
    []
  |> Array.ofList
  |> Array.rev

module DUHelper =
  open Microsoft.FSharp.Reflection
  let unionCases<'T> () =
    typeof<'T>
    |> FSharpType.GetUnionCases
    |> Seq.map (fun x -> FSharpValue.MakeUnion (x, Array.zeroCreate(x.GetFields().Length)) :?> 'T)
    |> Array.ofSeq

[<MethodImpl(MethodImplOptions.AggressiveInlining)>]
let inline vectorWrite (array : float32 []) (value : float32) =
  let vector = Vector<float32> value
  let mutable idx = 0
  let c = Vector<float32>.Count

  while idx <= array.Length - c do
    vector.CopyTo (array, idx)
    idx <- idx + c

  idx <- array.Length - array.Length % c

  while idx < array.Length && idx >= 0 do
    array[idx] <- value
    idx <- idx + 1

module Array =
  let inline create (count: int) (value: 'T) =
    let array: 'T[] = Array.zeroCreate count
    let vector = Vector<'T> value
    let mutable idx = 0
    let c = Vector<'T>.Count
    while idx <= array.Length - c do
      vector.CopyTo (array, idx)
      idx <- idx + c
    idx <- array.Length - array.Length % c
    while idx < array.Length && idx >= 0 do
      array[idx] <- value
      idx <- idx + 1
    array

type Ctx =
  {
    Refs   : Map<string, float32 []>
  }

let toNumRegs prg = (prg |> Array.maxBy fst |> fst) + 1

[<MethodImpl(MethodImplOptions.AggressiveInlining)>]
let eval (ctx : Ctx)  =
  let r = 4
  let l =  ctx.Refs |> Seq.head |> _.Value.Length
  let mutable mem = Array.init r (fun _ -> Array.create l nanf)
  let mutable ret = 0
  fun (prg : SSA) ->
    for t, x in prg do
      match x with
      | Bank  i -> ret <- i
      | Ref   r -> mem[t] <- ctx.Refs |> Map.find r
      | Const c -> vectorWrite mem[t] c // System.Buffer.BlockCopy
      | TrigFn f ->
        match f.Fn with
        | Sin   -> for i=0 to l-1 do mem[t][i] <-  sin (mem[f.A][i])
        | Cos   -> for i=0 to l-1 do mem[t][i] <-  cos (mem[f.A][i])
        | Tan   -> for i=0 to l-1 do mem[t][i] <-  tan (mem[f.A][i])
        | ASin  -> for i=0 to l-1 do mem[t][i] <- asin (mem[f.A][i])
        | ACos  -> for i=0 to l-1 do mem[t][i] <- acos (mem[f.A][i])
        | ATan  -> for i=0 to l-1 do mem[t][i] <- atan (mem[f.A][i])
        | Sinh  -> TensorPrimitives.Sinh (mem[f.A], mem[t])
        | Cosh  -> TensorPrimitives.Cosh (mem[f.A], mem[t])
        | Tanh  -> TensorPrimitives.Tanh (mem[f.A], mem[t])
        | ASinh -> for i=0 to l-1 do mem[t][i] <- float32 (Math.Asinh (float (mem[f.A][i])))
        | ACosh -> for i=0 to l-1 do mem[t][i] <- float32 (Math.Acosh (float (mem[f.A][i])))
        | ATanh -> for i=0 to l-1 do mem[t][i] <- float32 (Math.Atanh (float (mem[f.A][i])))
      | UnaryFn f ->
        match f.Fn with
        | Neg     -> TensorPrimitives.Negate  (mem[f.A], mem[t])
        | Abs     -> TensorPrimitives.Abs     (mem[f.A], mem[t])
        | NatLog  -> TensorPrimitives.Log     (mem[f.A], mem[t])
        | Exp     -> TensorPrimitives.Exp     (mem[f.A], mem[t])
        | Log2    -> TensorPrimitives.Log2    (mem[f.A], mem[t])
        | Sigmoid -> TensorPrimitives.Sigmoid (mem[f.A], mem[t])
        | Recip   -> for i=0 to l-1 do mem[t][i] <- 1f / mem[f.A][i]
        | Sign    -> for i=0 to l-1 do mem[t][i] <- if mem[f.A][i] > 0f then 1f else -1f
      | BinaryFn f ->
        match f.Fn with
        | Add -> TensorPrimitives.Add      (mem[f.A], mem[f.B], mem[t])
        | Sub -> TensorPrimitives.Subtract (mem[f.A], mem[f.B], mem[t])
        | Mul -> TensorPrimitives.Multiply (mem[f.A], mem[f.B], mem[t])
        | Div -> TensorPrimitives.Divide   (mem[f.A], mem[f.B], mem[t])
      | LogicalFn f ->
        match f.Fn with
        | Eq  -> for i=0 to l-1 do mem[t][i] <- if Numerical.fuzzyEq (mem[f.A][i]) (mem[f.B][i]) then 1f else 0f
        | Gt  -> for i=0 to l-1 do mem[t][i] <- if mem[f.A][i] > mem[f.B][i] then 1f else 0f
        | Or  -> for i=0 to l-1 do mem[t][i] <- if mem[f.A][i] > 0f || mem[f.B][i] > 0f then 1f else 0f
        | And -> for i=0 to l-1 do mem[t][i] <- if mem[f.A][i] > 0f && mem[f.B][i] > 0f then 1f else 0f
      | MathFn f ->
        let fs = f.F
        match f.Fn with
        | Pow  -> for i=0 to l-1 do mem[t][i] <- float32 (Math.Pow (float (mem[f.A][i]),      float fs))
        | Root -> for i=0 to l-1 do mem[t][i] <- float32 (Math.Pow (float (mem[f.A][i]), 1. / float fs))
        | Log  -> for i=0 to l-1 do mem[t][i] <- float32 (Math.Log (float (mem[f.A][i]),      float fs))
      | Math2Fn f ->
        match f.Fn with
        | AddMultiply -> TensorPrimitives.AddMultiply (mem[f.A], mem[f.B], f.F, mem[t])
        | MultiplyAdd -> TensorPrimitives.MultiplyAdd (mem[f.A], mem[f.B], f.F, mem[t])
      | AggFn f ->
        let n = int f.N
        match f.Fn with
        | Delay  -> for i=0 to l-1 do mem[t][i] <- if i < n then nanf else               mem[f.A][i-n]
        | Delta  -> for i=0 to l-1 do mem[t][i] <- if i < n then nanf else mem[f.A][i] - mem[f.A][i-n]
        | Min    -> for i=0 to l-1 do mem[t][i] <- if i < n-1 then nanf else ArraySegmentUtils.min    (ArraySegment (mem[f.A], i-(n-1), n))
        | Max    -> for i=0 to l-1 do mem[t][i] <- if i < n-1 then nanf else ArraySegmentUtils.max    (ArraySegment (mem[f.A], i-(n-1), n))
        | ArgMin -> for i=0 to l-1 do mem[t][i] <- if i < n-1 then nanf else ArraySegmentUtils.argMin (ArraySegment (mem[f.A], i-(n-1), n))
        | ArgMax -> for i=0 to l-1 do mem[t][i] <- if i < n-1 then nanf else ArraySegmentUtils.argMax (ArraySegment (mem[f.A], i-(n-1), n))
        | Sum    -> for i=0 to l-1 do mem[t][i] <- if i < n-1 then nanf else TensorPrimitives.Sum     (ReadOnlySpan (mem[f.A], i-(n-1), n))
        | Prd    -> for i=0 to l-1 do mem[t][i] <- if i < n-1 then nanf else TensorPrimitives.Product (ReadOnlySpan (mem[f.A], i-(n-1), n))
        | MA ->
          let mutable total = 0f
          let mutable numNans = 0
          let q = Queue<float32> n
          for i=0 to l-1 do
            let v = mem[f.A][i]
            q.Enqueue v
            if not (Single.IsNaN v) then total <- total + v else numNans <- numNans + 1
            if q.Count + numNans > n then
              let v = q.Dequeue ()
              if not (Single.IsNaN v) then total <- total - v else numNans <- numNans - 1
            mem[t][i] <- if i < n-1 then nanf else total / float32 (n - numNans)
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
        | GeomMA ->
          let mutable product = 1f
          let mutable numNans = 0
          let q = Queue<float32> n
          for i=0 to l-1 do
            let v = mem[f.A][i]
            mem[t][i] <- 
              if v <= 0f then nanf else
                q.Enqueue v
                if not (Single.IsNaN v) then product <- product * v else numNans <- numNans + 1
                if q.Count + numNans > n then
                  let v = q.Dequeue ()
                  if not (Single.IsNaN v) then product <- product / v else numNans <- numNans - 1
                if i < n then nanf else Math.Pow (float product, 1. / float (n - numNans)) |> float32
        | HarmMA ->
          let mutable sum = 0f
          let mutable numNans = 0
          let q = Queue<float32> n
          for i=0 to l-1 do
            let v = mem[f.A][i]
            mem[t][i] <- 
              if v <= 0f then nanf else
                q.Enqueue v
                if not (Single.IsNaN v) then sum <- sum + (1f / v) else numNans <- numNans + 1
                if q.Count + numNans > n then
                  let v = q.Dequeue ()
                  if not (Single.IsNaN v) then sum <- sum - (1f / v) else numNans <- numNans - 1
                if i < n then nanf else float32 (q.Count - numNans) / sum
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
