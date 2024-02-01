module AutoAlphaLib.Ast

open Microsoft.FSharp.Reflection

type TrigFn =
  | Sin
  | Cos
  | Tan
  | Sinh
  | Cosh
  | Tanh
  | ASin
  | ASinh
  | ACos
  | ACosh
  | ATan
  | ATanh

type UnaryFn =
  | Neg
  | Abs
  | Recip
  | NatLog
  | Exp
  | Sign
  | Log2
  | Sigmoid
  
type BinaryFn =
  | Add
  | Sub
  | Mul
  | Div

type LogicalFn =
  | Eq
  | Gt
  | Or
  | And

type MathFn =
  | Log
  | Pow
  | Root

type Math2Fn =
  | AddMultiply
  | MultiplyAdd
    
type AggFn =
  | Delay
  | Delta
  | Min
  | Max
  | ArgMin
  | ArgMax
  | Sum    
  | Prd
  | MA
  | ExpMA
  | GeomMA
  | HarmMA
  | Variance
  | Norm
  | SumOfSquares

type Agg2Fn =
  | Correlation
  | Covariance
  | CosineSimilarity
  | Distance
  | Dot
  | ProdOfDiff
  | ProdOfSums
  
  // SoftMax
  
let enums<'a> =
  FSharpType.GetUnionCases typeof<'a>
  |> Array.map (fun caseInfo -> FSharpValue.MakeUnion (caseInfo, [||]) :?> 'a)

let trigs    = enums<TrigFn>
let unaries  = enums<UnaryFn>
let binaries = enums<BinaryFn>
let logicals = enums<LogicalFn>
let maths    = enums<MathFn>
let math2s   = enums<Math2Fn>
let aggs     = enums<AggFn>
let agg2s    = enums<Agg2Fn>

let letters n = [| for i in 0..(n-1) -> string (char (int 'A' + i)) |]

type Ast =
  | Ref   of string
  | Const of float32
  | Trig    of {| Fn :    TrigFn;              A : Ast          |}
  | Unary   of {| Fn :   UnaryFn;              A : Ast          |}
  | Binary  of {| Fn :  BinaryFn;              A : Ast; B : Ast |}
  | Logical of {| Fn : LogicalFn;              A : Ast; B : Ast |}
  | Math    of {| Fn :    MathFn; F : float32; A : Ast          |}
  | Math2   of {| Fn :   Math2Fn; F : float32; A : Ast; B : Ast |}
  | Agg     of {| Fn :     AggFn; N :  uint32; A : Ast          |}
  | Agg2    of {| Fn :    Agg2Fn; N :  uint32; A : Ast; B : Ast |}
  // | LinRegFn  of {| Fn : LinRegFn;  N : int;   A : Ast |}
  // | FFT of int * Ast
  // | Wavelet of int * Ast 
  // | DemeanedBy of Ast * Ast []
  // | Case of (Ast * Ast) []
  // | CustomFn of (Ast [] -> float)
  
  override this.ToString () =
    match this with
    | Ref r -> $"({r})"
    | Const c -> $"({c})"
    | Trig    f -> $"({f.Fn} {f.A.ToString ()})"
    | Unary   f -> $"({f.Fn} {f.A.ToString ()})"
    | Binary  f -> $"({f.Fn} {f.A.ToString ()} {f.B.ToString ()})"
    | Logical f -> $"({f.Fn} {f.A.ToString ()} {f.B.ToString ()})"
    | Math    f -> $"({f.Fn} {f.F} {f.A.ToString ()})"
    | Math2   f -> $"({f.Fn} {f.F} {f.A.ToString ()} {f.B.ToString ()})"
    | Agg     f -> $"({f.Fn} {f.N} {f.A.ToString ()})"
    | Agg2    f -> $"({f.Fn} {f.N} {f.A.ToString ()} {f.B.ToString ()})"
    
  member this.Map (fn : Ast -> Ast) : Ast =
    fn <|
      match this with
      | Ref _ | Const _ -> this
      | Trig    f ->    Trig {| f with A = f.A.Map fn                 |}
      | Unary   f ->   Unary {| f with A = f.A.Map fn                 |}
      | Binary  f ->  Binary {| f with A = f.A.Map fn; B = f.B.Map fn |}
      | Logical f -> Logical {| f with A = f.A.Map fn; B = f.B.Map fn |}
      | Math    f ->    Math {| f with A = f.A.Map fn                 |}
      | Math2   f ->   Math2 {| f with A = f.A.Map fn; B = f.B.Map fn |}
      | Agg     f ->     Agg {| f with A = f.A.Map fn                 |}
      | Agg2    f ->    Agg2 {| f with A = f.A.Map fn; B = f.B.Map fn |}
  
  member this.Iter (fn : Ast -> unit) : unit =
    fn this
    match this with
    | Ref _ | Const _ -> ()
    | Trig    f ->  f.A.Iter fn
    | Unary   f -> f.A.Iter fn
    | Binary  f -> f.A.Iter fn; f.B.Iter fn
    | Logical f -> f.A.Iter fn; f.B.Iter fn
    | Math    f -> f.A.Iter fn
    | Math2   f -> f.A.Iter fn; f.B.Iter fn
    | Agg     f -> f.A.Iter fn
    | Agg2    f -> f.A.Iter fn; f.B.Iter fn

  member this.Refs : string Set =
    match this with
    | Ref r -> Set.singleton r
    | Const _ -> Set.empty
    | Trig    f -> f.A.Refs
    | Unary   f -> f.A.Refs
    | Binary  f -> f.A.Refs + f.B.Refs
    | Logical f -> f.A.Refs + f.B.Refs
    | Math    f -> f.A.Refs
    | Math2   f -> f.A.Refs + f.B.Refs
    | Agg     f -> f.A.Refs
    | Agg2    f -> f.A.Refs + f.B.Refs
  
  member this.Size : uint =
    match this with
    | Ref     _ -> 1u
    | Const   _ -> 1u
    | Trig    f -> 1u + f.A.Size
    | Unary   f -> 1u + f.A.Size
    | Binary  f -> 1u + f.A.Size + f.B.Size
    | Logical f -> 1u + f.A.Size + f.B.Size
    | Math    f -> 2u + f.A.Size
    | Math2   f -> 2u + f.A.Size + f.B.Size
    | Agg     f -> 2u + f.A.Size
    | Agg2    f -> 2u + f.A.Size + f.B.Size
   
  member this.Nudgeable : bool =
    match this with
    | Ref _ | Const _ | Trig _ | Unary _ | Binary _ | Logical _ -> false
    | Math _ | Math2 _ | Agg _ | Agg2 _ -> true
      
  member this.OptimizationCandidates (ns : uint32 []) (fs : float32 []) : Ast [] =
    match this with
    | Ref _ | Const _ | Trig _ | Unary _ | Binary _ | Logical _ -> failwith "OptimizationCandidates: this should never happen."
    | Math  fn -> fs |> Array.map (fun f -> Math  {| fn with F = f |})
    | Math2 fn -> fs |> Array.map (fun f -> Math2 {| fn with F = f |})
    | Agg   fn -> ns |> Array.map (fun n -> Agg   {| fn with N = n |})
    | Agg2  fn -> ns |> Array.map (fun n -> Agg2  {| fn with N = n |})

  member this.Nudge (nudgeBys : float []) : Ast [] =
    nudgeBys |> Array.collect (fun amt ->
      match this with
      | Ref _ | Const _ | Trig _ | Unary _ | Binary _ | Logical _ -> failwith "Nudge: this should never happen."
      | Math  fn -> [|Math  {| fn with F = float32 (float fn.F + (float fn.F * amt)) |}
                      Math  {| fn with F = float32 (float fn.F - (float fn.F * amt)) |}|]
      | Math2 fn -> [|Math2 {| fn with F = float32 (float fn.F + (float fn.F * amt)) |}
                      Math2 {| fn with F = float32 (float fn.F - (float fn.F * amt)) |}|]
      | Agg   fn -> [|Agg   {| fn with N =  uint32 (float fn.N + (float fn.N * amt)) |}
                      Agg   {| fn with N =  uint32 (float fn.N - (float fn.N * amt)) |}|]
      | Agg2  fn -> [|Agg2  {| fn with N =  uint32 (float fn.N + (float fn.N * amt)) |}
                      Agg2  {| fn with N =  uint32 (float fn.N - (float fn.N * amt)) |}|])
    |> Set.ofArray
    |> Set.toArray