module AutoAlphaLib.ReferenceEval

#nowarn "3517"

open System
open System.Linq
open System.Runtime.CompilerServices

open AutoAlphaLib.Ast

module private Array =
  [<MethodImpl(MethodImplOptions.AggressiveInlining)>]
  let inline prd (xs : 't []) : 't =
    let mutable acc = LanguagePrimitives.GenericOne<'t>
    for i = 0 to xs.Length - 1 do acc <- Checked.(*) acc xs[i]
    acc

let eval (l : int) (refs : Map<string, float32 []>) (st : Ast) : float32 [] =
  //let l = (refs |> Seq.head).Value.Length
  
  let rec go (t : Ast) : float32 [] =
    match t with
    | Ref r -> refs[r]
    | Const c -> Array.create l c
    | Trig f ->
      let fn = 
        match f.Fn with
        | Sin   -> sin
        | Cos   -> cos
        | Tan   -> tan
        | Sinh  -> sinh
        | Cosh  -> cosh
        | Tanh  -> tanh
        | ASin  -> asin
        | ASinh -> float >> Math.Asinh  >> float32
        | ACos  -> acos
        | ACosh -> float >> Math.Acosh >> float32
        | ATan  -> atan
        | ATanh -> float >> Math.Atanh >> float32
      go f.A |> Array.map fn
    | Unary f ->
      let fn = 
        match f.Fn with
        | Neg    -> (~-)
        | Abs    -> abs
        | Recip  -> fun x -> 1f / x
        | NatLog -> log
        | Exp    -> exp
        | Log2 -> fun x -> log x / log 2f
        | Sigmoid -> fun x -> 1f / (1f + exp -x)
        | Sign   -> fun x -> if x > 0f then 1f else -1f
      go f.A |> Array.map fn
    | Binary f ->
      let fn = match f.Fn with | Add -> (+) | Sub -> (-) | Mul -> (*) | Div -> (/)
      (go f.A, go f.B) ||> Array.map2 fn
    | Logical f ->
      let fn a b =
        match f.Fn with
        | Eq -> if Numerical.fuzzyEq a b then 1f else 0f
        | Gt -> if a > b then 1f else 0f
        | Or  -> if a > 0f || b > 0f then 1f else 0f
        | And -> if a > 0f && b > 0f then 1f else 0f
      (go f.A, go f.B) ||> Array.map2 fn
    | Math f ->
      let fn a =
        match f.Fn with
        | Pow  -> Math.Pow (float a,      float f.F) |> float32
        | Root -> Math.Pow (float a, 1. / float f.F) |> float32
        | Log  -> Math.Log (float a,      float f.F) |> float32
      go f.A |> Array.map fn
    | Math2 f ->
      match f.Fn with
      | AddMultiply -> (go f.A, go f.B) ||> Array.map2 (fun a b -> (a + b) * f.F)
      | MultiplyAdd -> (go f.A, go f.B) ||> Array.map2 (fun a b -> (a * b) + f.F)
    | Agg f ->
      let n = int f.N
      let app = Array.append (Array.create (n-1) nanf)
      match f.Fn with
      | Delay -> let acc = go f.A in acc |> Array.mapi (fun i _ -> if i < n then nanf else     acc[i-n])
      | Delta -> let acc = go f.A in acc |> Array.mapi (fun i x -> if i < n then nanf else x - acc[i-n])
      | Min    -> app (go f.A |> Array.windowed n |> Array.map (fun a ->
        let a = a |> Array.filter (not << Single.IsNaN)
        if a.Length = 0 then Single.MaxValue else a |> Array.min))
      | Max    -> app (go f.A |> Array.windowed n |> Array.map (fun a ->
       let a = a |> Array.filter (not << Single.IsNaN)
       if a.Length = 0 then Single.MinValue else a |> Array.max))
      | ArgMin -> app (go f.A |> Array.windowed n |> Array.map (fun w ->
        let min = w |> Array.minBy (function | n when Single.IsNaN n -> Single.MaxValue | n -> n)
        if Single.IsNaN min then nanf else w |> Array.findIndex (fun x -> x = min) |> float32))
      | ArgMax -> app (go f.A |> Array.windowed n |> Array.map (fun w ->
        let max = w |> Array.maxBy (function | n when Single.IsNaN n -> Single.MinValue | n -> n)
        if Single.IsNaN max then nanf else w |> Array.findIndex (fun x -> x = max) |> float32))
      | Sum    -> app (go f.A |> Array.windowed n |> Array.map Array.sum)
      | Prd    -> app (go f.A |> Array.windowed n |> Array.map Array.prd)
      | MA     -> app (go f.A |> Array.windowed n |> Array.map (fun a ->
        let a = a |> Array.filter (not << Single.IsNaN)
        if a.Length = 0 then 0f else a |> Array.average))
      | ExpMA  ->
        let k = 2f / (float32 n + 1f)
        let mutable prev = 0f
        let mutable start = true
        let vs = go f.A
        let mutable ret = Array.create vs.Length nanf
        for i, v in Array.zip [|0..vs.Length-1|] vs do
          ret[i] <-
            if Single.IsNaN v then if start then nanf else prev
            else if start then start <- false; prev <- v; v
                 else let v = (v * k) + (prev * (1f - k)) in prev <- v; v
        ret
      | GeomMA ->
        app (go f.A |> Array.windowed n |> Array.map (fun w ->
          let w = w |> Array.filter (not << Single.IsNaN)
          if w |> Array.contains 0f then nanf
          else
            let product = Array.fold (fun acc x -> acc * x) 1f w
            Math.Pow (float product, 1.0 / float w.Length) |> float32))
      | HarmMA ->
        app (go f.A |> Array.windowed n |> Array.map (fun w ->
          let w = w |> Array.filter (not << Single.IsNaN)
          if w |> Array.contains 0f then nanf else float32 w.Length / (w |> Array.sumBy (fun x -> 1f / x))))
      | Variance     -> app (go f.A |> Array.windowed n |> Array.map (fun w ->
        Array.sumBy (fun x -> (x - Array.average w) ** 2f) w / float32 (w.Length - 1)))
      | Norm         -> app (go f.A |> Array.windowed n |> Array.map (fun w ->
        w |> Array.map (fun x -> x ** 2f) |> Array.sum |> sqrt))
      | SumOfSquares -> app (go f.A |> Array.windowed n |> Array.map (fun w ->
        w |> Array.map (fun x -> x ** 2f) |> Array.sum))
    | Agg2 f ->
      let n = int f.N
      let app = Array.append (Array.create (n-1) nanf)
      match f.Fn with
      | Covariance ->
        app (Array.zip (go f.A) (go f.B) |> Array.windowed n |> Array.map (fun w ->
          let a, b = Array.unzip w
          let avgA, avgB = a |> Array.average, b |> Array.average
          let diffA = a |> Array.map (fun a -> a - avgA)
          let diffB = b |> Array.map (fun b -> b - avgB)
          ((diffA, diffB) ||> Array.map2 (*) |> Array.sum) / float32 (w.Length - 1)))
      | Correlation ->
        app (Array.zip (go f.A) (go f.B) |> Array.windowed n |> Array.map (fun w ->
          let a, b = Array.unzip w
          let avgA, avgB = a |> Array.average, b |> Array.average
          let num = (a, b) ||> Array.map2 (fun xi yi -> (xi - avgA) * (yi - avgB)) |> Array.sum
          let denomA = a |> Array.map (fun xi -> (xi - avgA) * (xi - avgA)) |> Array.sum
          let denomB = b |> Array.map (fun yi -> (yi - avgB) * (yi - avgB)) |> Array.sum 
          num / sqrt (denomA * denomB)))
      | CosineSimilarity ->
        app (Array.zip (go f.A) (go f.B) |> Array.windowed n |> Array.map (fun w ->
          let a, b = Array.unzip w
          let dot = (a,b) ||> Array.map2 (*) |> Array.sum
          let mag v = v |> Array.map (fun x -> x ** 2f) |> Array.sum |> sqrt
          let magA, magB = mag a, mag b
          if magA = 0f || magB = 0f then nanf else dot / (magA * magB)))
      | Distance   -> app (Array.zip (go f.A) (go f.B) |> Array.windowed n |> Array.map (fun w ->
        Array.unzip w ||> Array.map2 (fun x1 x2 -> (x1 - x2) * (x1 - x2)) |> Array.sum |> sqrt))
      | Dot        -> app (Array.zip (go f.A) (go f.B) |> Array.windowed n |> Array.map (fun w ->
        Array.unzip w ||> Array.map2 (*) |> Array.sum))
      | ProdOfDiff -> app (Array.zip (go f.A) (go f.B) |> Array.windowed n |> Array.map (fun w ->
        Array.unzip w ||> Array.map2 (-) |> Array.prd))
      | ProdOfSums -> app (Array.zip (go f.A) (go f.B) |> Array.windowed n |> Array.map (fun w ->
        Array.unzip w ||> Array.map2 (+) |> Array.prd))
  go st |> Array.map (fun x ->
    if Single.IsPositiveInfinity x || Single.IsNegativeInfinity x
    then nanf
    else x)

  