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