module AutoAlphaLib.Evolution

open System

open AutoAlphaLib.Ast
open AutoAlphaLib.SSAEval
open FSharp.Collections.ParallelSeq
open Smoosh

type Field =
  | Counts
  | Volumes
  | AvgPrices
  | BidSizeSums
  | BidSizeAvgs
  | BidAvgs
  | BifPriceDiff
  | AskSizeSums
  | AskSizeAvgs
  | AskAvgs
  | AskPriceDiff
  | SpreadAvgs

type Accessor =
  {
    Ticker : string
    Date   : DateTime
    Field  : Field
  }

type Var = Var of string

type RealizedRefs =
  {
    Ctx          : Map<Var, float32 []>
    ToUnderlying : Map<Var, Accessor>
  }

type Id = Guid

type Individual =
  {
    Id      : Id
    Refs    : RealizedRefs
    Ast     : Ast.Ast
    SSA     : SSA
  }

type Generation =
  {
    Gen : Individual []
  }

type Stats =
  {
    Child   : Id
    Novelty : float
  }
  

//let fs = [|0; 1; 2; 3; 4; 5|] |> Array.map (fun n -> float32 (Math.Pow (10., float n)))

//let ns = [|2; 4; 6; 8; 10|] |> Array.map (fun n -> n * n)

let filterNegNeg (ast : Ast.Ast) : bool =
  match ast with
  | Unary f ->
    match f.Fn with
    | Neg ->
      match f.A with
      | Unary f ->
        match f.Fn with
        | Neg -> false
        | _ -> true
      | _ -> true
    | _ -> true
  | _ -> true
  
let filterSubSame (ast : Ast.Ast) : bool =
  match ast with
  | Binary f ->
    match f.Fn with
    | Sub -> f.A <> f.B
    | _ -> true
  | _ -> true

let rec combinations n =
  let numbers = [|1..n|]
  let rec go n =
    match n with
    | 0 -> seq {[]}
    | n ->
      seq {
        for combo in go (n - 1) do
          for num in numbers do
            yield num :: combo
      }
  go n

let freshenCtx (ctx : Ctx) : Ctx =
  let new_refs   = letters ctx.Refs.Count
  let new_consts = letters ctx.Consts.Count
  let new_fs     = letters ctx.Fs.Count
  let new_ns     = letters ctx.Ns.Count
  {
    Refs   = (new_refs  , ctx.Refs   |> Map.toArray) ||> Array.map2 (fun k (_, v) ->     Ref.Ref k, v) |> Map.ofArray
    Consts = (new_consts, ctx.Consts |> Map.toArray) ||> Array.map2 (fun k (_, v) -> Const.Const k, v) |> Map.ofArray
    Fs     = (new_fs    , ctx.Fs     |> Map.toArray) ||> Array.map2 (fun k (_, v) ->           F k, v) |> Map.ofArray
    Ns     = (new_ns    , ctx.Ns     |> Map.toArray) ||> Array.map2 (fun k (_, v) ->           N k, v) |> Map.ofArray
  }

let optimize (ctx : Ctx) (a : Ast.Ast) =
  let refs, consts, fs, ns = a.NumberOfRefs, a.NumberOfConsts, a.NumberOfFs, a.NumberOfNs
  let new_refs   = letters refs   |> Array.map Ref.Ref
  let new_consts = letters consts |> Array.map Const.Const
  let new_fs     = letters fs     |> Array.map F
  let new_ns     = letters ns     |> Array.map N
  let   ref_combos = combinations refs
  let const_combos = combinations consts
  let     f_combos = combinations fs
  let     n_combos = combinations ns
    
  ref_combos |> PSeq.iter (fun ref_combo ->
    let refs = ref_combo |> List.map (fun i -> new_refs[i-1])
    for const_combo in const_combos do
      let consts = const_combo |> List.map (fun i -> new_consts[i-1])
      for f_combo in f_combos do
        let fs = f_combo |> List.map (fun i -> new_fs[i-1])
        for n_combo in n_combos do
          let ns = n_combo |> List.map (fun i -> new_ns[i-1])
          a
            .FreshRefs(    refs |> Array.ofList)
            .FreshConsts(consts |> Array.ofList)
            .FreshFs(        fs |> Array.ofList)
            .FreshNs(        ns |> Array.ofList)
          |> ignore)