module AutoAlphaLib.Numerical

// TODO: Adjustable
let EQ_EPS = 0.1f

let inline fuzzyEq (a : float32) (b : float32) =
  if LanguagePrimitives.GenericEqualityER a b
  then true
  else
    let MinNormal = float32 2.2250738585072014E-308
    let absA = abs a
    let absB = abs b
    let diff = abs (a - b)
    if a = 0f || b = 0f || absA + absB < MinNormal
    then diff < EQ_EPS * MinNormal
    else diff / (absA + absB) < EQ_EPS