module AutoAlphaLib.SIMDUtils

open System
open System.Numerics
open System.Runtime.CompilerServices
open System.Runtime.InteropServices

[<MethodImpl(MethodImplOptions.AggressiveInlining)>]
let inline sum (array : 'T ArraySegment) : 'T =
  if array.Count = 0 then Unchecked.defaultof<_>
  elif array.Count = 1 then array[0]
  else
    let mutable span = ReadOnlySpan<'T> (array.Array, array.Offset, array.Count)
    let mutable sum : 'T = LanguagePrimitives.GenericZero<'T>
    if Vector.IsHardwareAccelerated && span.Length > Vector<'T>.Count then
      let mutable sumVector = Vector<'T>.Zero
      let vectors = MemoryMarshal.Cast<'T, Vector<'T>>(span)
      for i in 0 .. vectors.Length - 1 do sumVector <- sumVector + vectors[i]
      sum <- Vector.Sum sumVector
      let remainder = span.Length % Vector<'T>.Count
      span <- span.Slice (span.Length - remainder)
    for i in 0 .. span.Length - 1 do sum <- sum + span[i]
    sum

[<MethodImpl(MethodImplOptions.AggressiveInlining)>]
let inline product (arraySegment: ArraySegment<'T>) : 'T =
  if arraySegment.Count = 0 then Unchecked.defaultof<_>
  elif arraySegment.Count = 1 then arraySegment.Array[arraySegment.Offset]
  else
    let mutable span = ReadOnlySpan<'T> (arraySegment.Array, arraySegment.Offset, arraySegment.Count)
    let mutable product : 'T = LanguagePrimitives.GenericOne<'T>
    if Vector.IsHardwareAccelerated && span.Length > Vector<'T>.Count then
      let mutable productVector = Vector<'T>.One
      let vectors = MemoryMarshal.Cast<'T, Vector<'T>>(span)
      for i in 0 .. vectors.Length - 1 do productVector <- productVector * vectors[i]
      for i in 0 .. Vector<'T>.Count - 1 do product <- product * productVector[i]
      let remainder = span.Length % Vector<'T>.Count
      span <- span.Slice(0, span.Length - remainder)
    for i in 0 .. span.Length - 1 do product <- product * span[i]
    product