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
  
  // ???
  // SoftMax
  
let enums<'a> =
  FSharpType.GetUnionCases typeof<'a>
  |> Array.map (fun caseInfo -> FSharpValue.MakeUnion (caseInfo, [||]) :?> 'a)

let trigs = enums<TrigFn>
let unaries = enums<UnaryFn>
let binaries = enums<BinaryFn>
let logicals = enums<LogicalFn>
let maths = enums<MathFn>
let math2s = enums<Math2Fn>
let aggs = enums<AggFn>
let agg2s = enums<Agg2Fn>

type Ref = Ref of string
type Const = Const of string
type F = F of string
type N = N of string

let private letters n = [| for i in 0..(n-1) -> string (char (int 'A' + i)) |]


type Ast =
  | Ref   of Ref
  | Const of Const
  | Trig    of {| Fn :    TrigFn;        A : Ast          |}
  | Unary   of {| Fn :   UnaryFn;        A : Ast          |}
  | Binary  of {| Fn :  BinaryFn;        A : Ast; B : Ast |}
  | Logical of {| Fn : LogicalFn;        A : Ast; B : Ast |}
  | Math    of {| Fn :    MathFn; F : F; A : Ast          |}
  | Math2   of {| Fn :   Math2Fn; F : F; A : Ast; B : Ast |}
  | Agg     of {| Fn :     AggFn; N : N; A : Ast          |}
  | Agg2    of {| Fn :    Agg2Fn; N : N; A : Ast; B : Ast |}
  // | LinRegFn  of {| Fn : LinRegFn;  N : int;   A : Ast |}
  // | FFT of int * Ast
  // | Wavelet of int * Ast 
  // | DemeanedBy of Ast * Ast []
  // | Case of (Ast * Ast) []
  // | CustomFn of (Ast [] -> float)
  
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
  
  member this.Refs : Ref Set =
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
    
  member this.Consts : Const Set =
    match this with
    | Ref _  -> Set.empty
    | Const c -> Set.singleton c
    | Trig    f -> f.A.Consts
    | Unary   f -> f.A.Consts
    | Binary  f -> f.A.Consts + f.B.Consts
    | Logical f -> f.A.Consts + f.B.Consts
    | Math    f -> f.A.Consts
    | Math2   f -> f.A.Consts + f.B.Consts
    | Agg     f -> f.A.Consts
    | Agg2    f -> f.A.Consts + f.B.Consts
        
  member this.Fs : F Set =
    match this with
    | Ref _  -> Set.empty
    | Const _ -> Set.empty
    | Trig    f -> f.A.Fs
    | Unary   f -> f.A.Fs
    | Binary  f -> f.A.Fs + f.B.Fs
    | Logical f -> f.A.Fs + f.B.Fs
    | Math    f -> f.A.Fs          + Set.singleton f.F
    | Math2   f -> f.A.Fs + f.B.Fs + Set.singleton f.F
    | Agg     f -> f.A.Fs
    | Agg2    f -> f.A.Fs + f.B.Fs
    
  member this.Ns : N Set =
    match this with
    | Ref _  -> Set.empty
    | Const _ -> Set.empty
    | Trig    f -> f.A.Ns
    | Unary   f -> f.A.Ns
    | Binary  f -> f.A.Ns + f.B.Ns
    | Logical f -> f.A.Ns + f.B.Ns
    | Math    f -> f.A.Ns
    | Math2   f -> f.A.Ns + f.B.Ns
    | Agg     f -> f.A.Ns          + Set.singleton f.N
    | Agg2    f -> f.A.Ns + f.B.Ns + Set.singleton f.N
    
  member this.NumberOfRefs : int =
    match this with
    | Ref _ -> 1
    | Const _ -> 0
    | Trig    f -> f.A.NumberOfRefs
    | Unary   f -> f.A.NumberOfRefs
    | Binary  f -> f.A.NumberOfRefs + f.B.NumberOfRefs
    | Logical f -> f.A.NumberOfRefs + f.B.NumberOfRefs
    | Math    f -> f.A.NumberOfRefs
    | Math2   f -> f.A.NumberOfRefs + f.B.NumberOfRefs
    | Agg     f -> f.A.NumberOfRefs
    | Agg2    f -> f.A.NumberOfRefs + f.B.NumberOfRefs

    member this.NumberOfConsts : int =
      match this with
      | Ref _ -> 0
      | Const _ -> 1
      | Trig    f -> f.A.NumberOfConsts
      | Unary   f -> f.A.NumberOfConsts
      | Binary  f -> f.A.NumberOfConsts + f.B.NumberOfConsts
      | Logical f -> f.A.NumberOfConsts + f.B.NumberOfConsts
      | Math    f -> f.A.NumberOfConsts
      | Math2   f -> f.A.NumberOfConsts + f.B.NumberOfConsts
      | Agg     f -> f.A.NumberOfConsts
      | Agg2    f -> f.A.NumberOfConsts + f.B.NumberOfConsts
  
    member this.NumberOfFs : int =
      match this with
      | Ref _ -> 0
      | Const _ -> 0
      | Trig    f ->     f.A.NumberOfFs
      | Unary   f ->     f.A.NumberOfFs
      | Binary  f ->     f.A.NumberOfFs + f.B.NumberOfFs
      | Logical f ->     f.A.NumberOfFs + f.B.NumberOfFs
      | Math    f -> 1 + f.A.NumberOfFs
      | Math2   f -> 1 + f.A.NumberOfFs + f.B.NumberOfFs
      | Agg     f ->     f.A.NumberOfFs
      | Agg2    f ->     f.A.NumberOfFs + f.B.NumberOfFs
  
    member this.NumberOfNs : int =
      match this with
      | Ref _ -> 0
      | Const _ -> 0
      | Trig    f ->     f.A.NumberOfNs
      | Unary   f ->     f.A.NumberOfNs
      | Binary  f ->     f.A.NumberOfNs + f.B.NumberOfNs
      | Logical f ->     f.A.NumberOfNs + f.B.NumberOfNs
      | Math    f ->     f.A.NumberOfNs
      | Math2   f ->     f.A.NumberOfNs + f.B.NumberOfNs
      | Agg     f -> 1 + f.A.NumberOfNs
      | Agg2    f -> 1 + f.A.NumberOfNs + f.B.NumberOfNs
  
  member this.FreshRefs : Ast =
    let mutable new_refs = letters this.NumberOfRefs
    let rec go (a : Ast) : Ast =
      match a with
      | Ref _ ->
        let r = new_refs[0]
        new_refs <- new_refs[1..]
        Ref (Ref.Ref r)
      | Const _ -> a
      | Trig    f -> Trig    {| f with A = go f.A |}
      | Unary   f -> Unary   {| f with A = go f.A |}
      | Binary  f -> Binary  {| f with A = go f.A; B = go f.B |}
      | Logical f -> Logical {| f with A = go f.A; B = go f.B |}
      | Math    f -> Math    {| f with A = go f.A |}
      | Math2   f -> Math2   {| f with A = go f.A; B = go f.B |}
      | Agg     f -> Agg     {| f with A = go f.A |}
      | Agg2    f -> Agg2    {| f with A = go f.A; B = go f.B |}
    go this
    
  member this.FreshConsts : Ast =
    let mutable new_consts = letters this.NumberOfConsts  
    let rec go (a : Ast) : Ast =
      match a with
      | Ref _ -> a
      | Const _ ->
        let c = new_consts[0]
        new_consts <- new_consts[1..]
        Const (Const.Const c)
      | Trig    f -> Trig    {| f with A = go f.A |}
      | Unary   f -> Unary   {| f with A = go f.A |}
      | Binary  f -> Binary  {| f with A = go f.A; B = go f.B |}
      | Logical f -> Logical {| f with A = go f.A; B = go f.B |}
      | Math    f -> Math    {| f with A = go f.A |}
      | Math2   f -> Math2   {| f with A = go f.A; B = go f.B |}
      | Agg     f -> Agg     {| f with A = go f.A |}
      | Agg2    f -> Agg2    {| f with A = go f.A; B = go f.B |}
    go this

  member this.FreshFs : Ast =
    let mutable new_fs = letters this.NumberOfFs
    let rec go (a : Ast) : Ast =
      match a with
      | Ref _ -> a
      | Const _ -> a
      | Trig    f -> Trig    {| f with A = go f.A |}
      | Unary   f -> Unary   {| f with A = go f.A |}
      | Binary  f -> Binary  {| f with A = go f.A; B = go f.B |}
      | Logical f -> Logical {| f with A = go f.A; B = go f.B |}
      | Math    f ->
        let new_f = new_fs[0]
        new_fs <- new_fs[1..]
        Math    {| f with F = F new_f; A = go f.A |}
      | Math2   f ->
        let new_f = new_fs[0]
        new_fs <- new_fs[1..]        
        Math2   {| f with F = F new_f; A = go f.A; B = go f.B |}
      | Agg     f -> Agg     {| f with A = go f.A |}
      | Agg2    f -> Agg2    {| f with A = go f.A; B = go f.B |}
    go this

  member this.FreshNs : Ast =
    let mutable new_ns = letters this.NumberOfNs
    let rec go (a : Ast) : Ast =
      match a with
      | Ref _ -> a
      | Const _ -> a
      | Trig    f -> Trig    {| f with A = go f.A |}
      | Unary   f -> Unary   {| f with A = go f.A |}
      | Binary  f -> Binary  {| f with A = go f.A; B = go f.B |}
      | Logical f -> Logical {| f with A = go f.A; B = go f.B |}
      | Math    f -> Math    {| f with A = go f.A |}
      | Math2   f -> Math2   {| f with A = go f.A; B = go f.B |}
      | Agg     f ->
        let new_n = new_ns[0]
        new_ns <- new_ns[1..]     
        Agg     {| f with N = N new_n; A = go f.A |}
      | Agg2    f ->
        let new_n = new_ns[0]
        new_ns <- new_ns[1..]     
        Agg2    {| f with N = N new_n; A = go f.A; B = go f.B |}
    go this