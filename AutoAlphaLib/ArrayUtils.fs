module AutoAlphaLib.ArrayUtils

open System.Numerics
open System.Runtime.CompilerServices

module Array =
  [<MethodImpl(MethodImplOptions.AggressiveInlining)>]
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
  let inline prd (xs : 't []) : 't =
    let mutable acc = LanguagePrimitives.GenericOne<'t>
    for i = 0 to xs.Length - 1 do acc <- Checked.(*) acc xs[i]
    acc
    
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