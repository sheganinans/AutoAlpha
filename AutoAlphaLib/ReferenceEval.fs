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

let variance (data : float32 []) =
  //let data = data |> Array.filter (not << Single.IsNaN)
  let mean = Array.average data
  let sumOfSquaredDifferences = Array.sumBy (fun x -> (x - mean) ** 2f) data
  sumOfSquaredDifferences / float32 (data.Length - 1)

// let eval (consts : Map<string, float32>) (refs : Map<string, float32 []>) (st : Ast) : float32 [] =
//   let l = (refs |> Seq.head).Value.Length
//   
//   let rec go (t : Ast) : float32 [] =
//     match t with
//     | Ref r -> refs[r]
//     | Const c -> Array.create l consts[c]
//     | Trig f ->
//       let fn = 
//         match f.Fn with
//         | Sin   -> sin
//         | Cos   -> cos
//         | Tan   -> tan
//         | Sinh  -> sinh
//         | Cosh  -> cosh
//         | Tanh  -> tanh
//         | ASin  -> asin
//         | ASinh -> float >> Math.Asinh  >> float32
//         | ACos  -> acos
//         | ACosh -> float >> Math.Acosh >> float32
//         | ATan  -> atan
//         | ATanh -> float >> Math.Atanh >> float32
//       go f.A |> Array.map fn
//     | Unary f ->
//       let fn = 
//         match f.Fn with
//         | Neg    -> (~-)
//         | Abs    -> abs
//         | Recip  -> fun x -> 1f / x
//         | NatLog -> log
//         | Exp    -> exp
//         | Sign   -> fun x -> if x > 0f then 1f else -1f
//       go f.A |> Array.map fn
//     | Binary f ->
//       let fn =
//         match f.Fn with
//         | Add -> (+)
//         | Sub -> (-)
//         | Mul -> (*)
//         | Div -> (/)
//       (go f.A, go f.B) ||> Array.map2 fn
//     | Logical f ->
//       let fn a b =
//         match f.Fn with
//         | Eq -> if Numerical.fuzzyEq a b then 1f else 0f
//         | Gt -> if a > b then 1f else 0f
//         | Or  -> if a > 0f || b > 0f then 1f else 0f
//         | And -> if a > 0f && b > 0f then 1f else 0f
//       (go f.A, go f.B) ||> Array.map2 fn
//     | Math f ->
//       let fn a =
//         match f.Fn with
//         | Pow  -> Math.Pow (float a,      float f.F) |> float32
//         | Root -> Math.Pow (float a, 1. / float f.F) |> float32
//         | Log  -> Math.Log (float a,      float f.F) |> float32
//       go f.A |> Array.map fn
//     | Agg f ->
//       let app = Array.append (Array.create (f.N-1) nanf)
//       match f.Fn with
//       | Delay -> let acc = go f.A in acc |> Array.mapi (fun i _ -> if i < f.N then nanf else     acc[i-f.N])
//       | Delta -> let acc = go f.A in acc |> Array.mapi (fun i x -> if i < f.N then nanf else x - acc[i-f.N])
//       | Min    -> app (go f.A |> Array.windowed f.N |> Array.map (Array.filter (not << Single.IsNaN) >> Array.min))
//       | Max    -> app (go f.A |> Array.windowed f.N |> Array.map (Array.filter (not << Single.IsNaN) >> Array.max))
//       | ArgMin -> app (go f.A |> Array.windowed f.N |> Array.map (fun w ->
//         let min = w |> Array.minBy (function | n when Single.IsNaN n -> Single.MaxValue | n -> n)
//         if Single.IsNaN min then nanf else w |> Array.findIndex (fun x -> x = min) |> float32))
//       | ArgMax -> app (go f.A |> Array.windowed f.N |> Array.map (fun w ->
//         let max = w |> Array.maxBy (function | n when Single.IsNaN n -> Single.MinValue | n -> n)
//         if Single.IsNaN max then nanf else w |> Array.findIndex (fun x -> x = max) |> float32))
//       | Sum    -> app (go f.A |> Array.windowed f.N |> Array.map Array.sum)
//       | Prd    -> app (go f.A |> Array.windowed f.N |> Array.map Array.prd)
//       | MA     -> app (go f.A |> Array.windowed f.N |> Array.map (Array.filter (not << Single.IsNaN) >> Array.average))
//       | ExpMA  ->
//         let k = 2f / (float32 f.N + 1f)
//         let mutable prev = 0f
//         let mutable start = true
//         let vs = go f.A
//         let mutable ret = Array.create vs.Length nanf
//         for i, v in Array.zip [|0..vs.Length-1|] vs do
//           ret[i] <-
//             if Single.IsNaN v then if start then nanf else prev
//             else if start then start <- false; prev <- v; v
//                  else let v = (v * k) + (prev * (1f - k)) in prev <- v; v
//         ret
//       | GeomMA ->
//         app (go f.A
//             |> Array.windowed f.N
//             |> Array.map (fun w ->
//                 let w = w |> Array.filter (not << Single.IsNaN)
//                 if w |> Array.contains 0f then nanf
//                 else
//                   let product = Array.fold (fun acc x -> acc * x) 1f w
//                   Math.Pow (float product, 1.0 / float w.Length) |> float32))
//       | HarmMA ->
//         app (go f.A
//             |> Array.windowed f.N
//             |> Array.map (fun w ->
//                 let w = w |> Array.filter (not << Single.IsNaN)
//                 if w |> Array.contains 0f then nanf
//                 else
//                   let harmonicSum = Array.sumBy (fun x -> 1f / x) w
//                   float32 w.Length / harmonicSum))
//       | Variance -> app (go f.A |> Array.windowed f.N |> Array.map          variance)
//     | Agg2 f ->
//       let app = Array.append (Array.create (f.N-1) nanf)
//       match f.Fn with
//       | Covariance ->
//         app (Array.zip (go f.A) (go f.B) |> Array.windowed f.N |> Array.map (fun w ->
//           let a, b = Array.unzip w
//           let avgA, avgB = a |> Array.average, b |> Array.average
//           let diffA = a |> Array.map (fun a -> a - avgA)
//           let diffB = b |> Array.map (fun b -> b - avgB)
//           ((diffA, diffB) ||> Array.map2 (*) |> Array.sum) / float32 (w.Length - 1)))
//   go st