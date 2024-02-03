module AutoAlphaLib.Numerical

open System

// TODO: Adjustable
let EQ_EPS = 1f

let inline fuzzyEq (a : float32) (b : float32) =
  LanguagePrimitives.GenericEqualityER a b ||
  Single.IsNaN a && Single.IsNaN b ||
  let diff = abs (a - b)
  diff < EQ_EPS ||
  let MinNormal = float32 2.2250738585072014E-308
  let absA = abs a
  let absB = abs b
  let sumAbs = absA + absB
  if sumAbs < MinNormal then diff < (EQ_EPS * MinNormal)
  else (diff / sumAbs) < EQ_EPS