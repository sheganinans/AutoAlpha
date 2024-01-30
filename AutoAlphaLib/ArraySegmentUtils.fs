module AutoAlphaLib.ArraySegmentUtils

open System
open System.Numerics
open System.Numerics.Tensors
open System.Runtime.CompilerServices
  
[<MethodImpl(MethodImplOptions.AggressiveInlining)>]
let inline min (array : _ ArraySegment) = 
  let mutable res = Single.MaxValue
  for i=0 to array.Count - 1 do let curr = array[i] in if curr < res then res <- curr
  res
  
[<MethodImpl(MethodImplOptions.AggressiveInlining)>]
let inline max (array : _ ArraySegment) = 
  let mutable res = Single.MinValue
  for i=0 to array.Count - 1 do let curr = array[i] in if curr > res then res <- curr
  res
  
[<MethodImpl(MethodImplOptions.AggressiveInlining)>]
let argMin (xs : float32 ArraySegment) : float32 =
  let mutable res = Single.MaxValue
  let mutable idx = 0
  for i=0 to xs.Count - 1 do let curr = xs[i] in idx <- if curr < res then res <- curr; i else idx
  float32 idx

[<MethodImpl(MethodImplOptions.AggressiveInlining)>]
let argMax (xs : float32 ArraySegment) : float32 =
  let mutable res = Single.MinValue
  let mutable idx = 0
  for i=0 to xs.Count - 1 do let curr = xs[i] in idx <- if curr > res then res <- curr; i else idx
  float32 idx
  
[<MethodImpl(MethodImplOptions.AggressiveInlining)>]
let inline findIndex predicate (array: _ ArraySegment) =
  let len = array.Count
  let rec go n =
    if n >= len then raise (Exception "Eval.ArraySegment.findIndex")
    elif predicate array[n]
      then n
      else go (n + 1)
  go 0
  
[<MethodImpl(MethodImplOptions.AggressiveInlining)>]
let inline average (array: 'T ArraySegment) =
  if array.Count = 0 then raise (Exception "Eval.ArraySegment.average: empty array")
  let mutable acc = LanguagePrimitives.GenericZero<'T>
  for i = 0 to array.Count - 1 do acc <- Checked.(+) acc array[i]
  LanguagePrimitives.DivideByInt<'T> acc array.Count

[<MethodImpl(MethodImplOptions.AggressiveInlining)>]
let inline contains value (array:'T ArraySegment) =
  let mutable state = false
  let mutable i = 0
  while not state && i < array.Count do
    state <- value = array[i]
    i <- i + 1
  state
  
[<MethodImpl(MethodImplOptions.AggressiveInlining)>]
let windowed n (array: 'T []) : 'T ArraySegment seq =
  Seq.init (array.Length - (n - 1)) (fun i -> ArraySegment (array, i, n))
  
[<MethodImpl(MethodImplOptions.AggressiveInlining)>]
let inline pearsons (a : float32 ArraySegment) (b : float32 ArraySegment) =
  // let mutable n = 0f
  // let mutable r = 0f
  // let mutable meanA = 0f
  // let mutable meanB = 0f
  // let mutable varA = 0f
  // let mutable varB = 0f
  // for i = 0 to a.Count - 1 do
  //   let currentA, currentB = a[i], b[i]
  //   let deltaA = currentA - meanA
  //   let scaleDeltaA = deltaA / (n + 1f)
  //   let deltaB = currentB - meanB
  //   let scaleDeltaB = deltaB / n
  //   meanA <- meanA + scaleDeltaA
  //   meanB <- meanB + scaleDeltaB
  //   varA <- varA + scaleDeltaA * deltaA * (n - 1f)
  //   varB <- varB + scaleDeltaB * deltaB * (n - 1f)
  //   r <- r + (deltaA * deltaB * (n - 1f)) / n
  // r / sqrt (varA * varB)
  if a.Count <> b.Count then raise (Exception "Eval.pearsons: Array segments must be of equal length")
  if a.Count < 2 then raise (Exception "Eval.pearsons: Need at least two data points")
  let mutable aAcc = 0f
  let mutable bAcc = 0f
  let mutable abAcc = 0f
  let mutable asAcc = 0f
  let mutable bsAcc = 0f
  for i = 0 to a.Count - 1 do
    let a, b = a[i], b[i]
    aAcc <- aAcc + a
    bAcc <- bAcc + b
    abAcc <- abAcc + (a * b)
    asAcc <- asAcc + (a * a)
    bsAcc <- bsAcc + (b * b)
  let n = float32 a.Count
  ((n * abAcc) - (aAcc * bAcc)) / sqrt (((n * asAcc) - (aAcc * aAcc)) * ((n * bsAcc) - (bAcc * bAcc)))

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

[<MethodImpl(MethodImplOptions.AggressiveInlining)>]
let inline covariance (a : float32 ArraySegment) (b : float32 ArraySegment) : float32 =
  let mutable retA = (Array.create a.Count Unchecked.defaultof<float32>).AsSpan ()
  let mutable retB = (Array.create b.Count Unchecked.defaultof<float32>).AsSpan ()
  TensorPrimitives.Subtract (a.AsSpan (), average a, retA)
  TensorPrimitives.Subtract (b.AsSpan (), average b, retB)
  TensorPrimitives.Multiply (retA, retB, retA)
  TensorPrimitives.Sum retA / float32 (a.Count - 1)

[<MethodImpl(MethodImplOptions.AggressiveInlining)>]
let inline variance (xs : float32 ArraySegment) : float32 = 
  let mutable ret = (Array.create xs.Count Unchecked.defaultof<float32>).AsSpan ()
  TensorPrimitives.Subtract (xs, average xs, ret)
  TensorPrimitives.SumOfSquares ret / float32 (xs.Count - 1)
 