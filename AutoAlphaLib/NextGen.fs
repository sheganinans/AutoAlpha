module AutoAlphaLib.NextGen

open System
open AutoAlphaLib.Ast
open FSharp.Collections.ParallelSeq

let PHI = 1.6180339887498948482045868343656381177203091798057628621354486227

let _horizons = Array.init 8 (fun i -> int <| 2. * (PHI**(float i)))

let consts = _horizons |> Array.map (float32 >> Const)
let fs = _horizons |> Array.map float32
let ns = _horizons |> Array.map uint32

let cross c1 c2 = Seq.collect (fun e1 -> Seq.map (fun e2 -> (e1, e2)) c2) c1

#nowarn "25"

let genLevel1 (refs : string []) =
  let refs = refs |> Array.map Ref
  let cs = cross refs refs |> Array.ofSeq
  //let cs2 = cs |> Array.ofSeq |> Array.map (fun (a,b) -> b,a)
  //let crosses = Array.append cs cs2
  let crosses = cs
  //let ts = refs |> Array.map (fun f -> Trig {| Fn = TrigFn.Sin; A = f |})
  //let ts = trigs |> Array.collect (fun f -> ts |> Array.map (fun (Trig t) -> Trig {| t with Fn = f |}))
  
  let us = refs |> Array.map (fun f -> Unary {| Fn = UnaryFn.Abs; A = f |})
  let us = unaries |> Array.collect (fun f -> us |> Array.map (fun (Unary u) -> Unary {| u with Fn = f |}))
  
  let bs = crosses |> Array.map (fun (a,b) -> Binary {| Fn = BinaryFn.Add; A = a; B = b |})
  let bs = binaries |> Array.collect (fun f -> bs |> Array.map (fun (Binary b) -> Binary {| b with Fn = f |}))
  
  //let ls = crosses |> Array.map (fun (a,b) -> Logical {| Fn = LogicalFn.And; A = a; B = b |})
  //let ls = logicals |> Array.collect (fun f -> ls |> Array.map (fun (Logical l) -> Logical {| l with Fn = f |}))
  
  let crossM = cross fs maths |> Array.ofSeq
  let ms = refs |> Array.map (fun f -> Math {| Fn = MathFn.Log; F = 0f; A = f |})
  let ms = crossM |> Array.collect (fun (c, f) -> ms |> Array.map (fun (Math m) -> Math {| m with Fn = f; F = c; |}))
  
  // let crossWithConst = cross fs crosses |> Array.ofSeq
  // let m2s = crossWithConst |> Array.map (fun (c, (a,b)) -> Math2 {| Fn = Math2Fn.AddMultiply; F = c; A = a; B = b |})
  // let m2s = math2s |> Array.collect (fun f -> m2s |> Array.map (fun (Math2 m) -> Math2 {| m with Fn = f |}))
  //
  let constCrossRef = cross ns refs |> Array.ofSeq
  let as_ = constCrossRef |> Array.map (fun (n, r) -> Agg {| Fn = AggFn.Delay; N = n; A = r |})
  let as_ = aggs |> Array.collect (fun f -> as_ |> Array.map (fun (Agg a) -> Agg {| a with Fn = f |}))
  
  let constCross = cross ns crosses |> Array.ofSeq
  let a2s = constCross |> Array.map (fun (n, (a,b)) -> Agg2 {| Fn = Agg2Fn.Dot; N = n; A = a; B = b |})
  let a2s = agg2s |> Array.collect (fun f -> a2s |> Array.map (fun (Agg2 a) -> Agg2 {| a with Fn = f |}))
  
  [| //ts
     us; bs
     //ls
     ms
     //m2s
     as_; a2s |] |> Array.collect id
  
let nextGen (prevGen : Ast []) : Ast seq =
  let crosses = cross prevGen prevGen
  
  let ts = prevGen |> PSeq.map (fun i -> Trig {| Fn = TrigFn.Sin; A = i |})
  let ts = trigs |> PSeq.collect (fun f -> ts |> Seq.map (fun (Trig t) -> Trig {| t with Fn = f |}))
  
  let us = prevGen |> PSeq.map (fun i -> Unary {| Fn = UnaryFn.Abs; A = i |})
  let us = unaries |> PSeq.collect (fun f -> us |> Seq.map (fun (Unary u) -> Unary {| u with Fn = f |}))
  
  let bs = crosses |> PSeq.map (fun (a,b) -> Binary {| Fn = BinaryFn.Add; A = a; B = b |})
  let bs = binaries |> PSeq.collect (fun f -> bs |> Seq.map (fun (Binary b) -> Binary {| b with Fn = f |}))
  
  let ls = crosses |> PSeq.map (fun (a,b) -> Logical {| Fn = LogicalFn.And; A = a; B = b |})
  let ls = logicals |> PSeq.collect (fun f -> ls |> Seq.map (fun (Logical l) -> Logical {| l with Fn = f |}))
  
  let crossM = cross fs maths
  let ms = prevGen |> PSeq.map (fun f -> Math {| Fn = MathFn.Log; F = 0f; A = f |})
  let ms = crossM |> PSeq.collect (fun (c, f) -> ms |> Seq.map (fun (Math m) -> Math {| m with Fn = f; F = c |}))
  
  // let crossWithConst = cross fs crosses
  // let m2s = crossWithConst |> PSeq.map (fun (c, (a,b)) -> Math2 {| Fn = Math2Fn.AddMultiply; F = c; A = a; B = b |})
  // let m2s = math2s |> PSeq.collect (fun f -> m2s |> Seq.map (fun (Math2 m) -> Math2 {| m with Fn = f |}))
  //
  let constCrossRef = cross ns prevGen
  let as_ = constCrossRef |> PSeq.map (fun (n, r) -> Agg {| Fn = AggFn.Delay; N = n; A = r |})
  let as_ = aggs |> PSeq.collect (fun f -> as_ |> Seq.map (fun (Agg a) -> Agg {| a with Fn = f |}))
  
  let constCross = cross ns crosses
  let a2s = constCross |> PSeq.map (fun (n, (a,b)) -> Agg2 {| Fn = Agg2Fn.Dot; N = n; A = a; B = b |})
  let a2s = agg2s |> PSeq.collect (fun f -> a2s |> Seq.map (fun (Agg2 a) -> Agg2 {| a with Fn = f |}))
  
  [| //ts
     us; bs
     //ls
     ms; 
     //m2s
     as_; a2s |] |> Seq.collect id