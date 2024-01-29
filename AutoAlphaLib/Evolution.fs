module AutoAlphaLib.Evolution

open System

open System.IO
open AutoAlphaLib.Ast
open AutoAlphaLib.SSAEval
open FSharp.Collections.ParallelSeq
open K4os.Compression.LZ4.Internal
open K4os.Compression.LZ4.Streams
open ParquetSharp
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
  
//let fs = [|0; 1; 2; 3; 4; 5|] |> Array.map (fun n -> float32 (Math.Pow (10., float n)))

//let ns = [|2; 4; 6; 8; 10|] |> Array.map (fun n -> n * n)

let evolve () =
  let dir = "/home/jinn/src/AutoAlpha/full_data/FB/"
  let dataMap = 
    Directory.GetFiles dir
    |> Array.filter (fun f -> f.EndsWith ".parquet.lz4")
    |> PSeq.map (fun f ->
      let d = ((f.Split '/' |> Array.last).Split('.')[0]).Split '-'
      DateTime (int d[0], int d[1], int d[2]))
    |> PSeq.map (fun d ->
      let f = $"{dir}/{d.Year}-%02i{d.Month}-%02i{d.Day}.parquet.lz4"
      use source = LZ4Stream.Decode (File.OpenRead f)
      use ms = new MemoryStream ()
      source.CopyTo ms
      use file = new ParquetFileReader (ms)
      use rowGroup = file.RowGroup 0
      let n = int rowGroup.MetaData.NumRows
      let size    = rowGroup.Column(2).LogicalReader<uint>().ReadAll   n |> Array.map float32
      let price   = rowGroup.Column(4).LogicalReader<float>().ReadAll  n |> Array.map float32
      let bidSize = rowGroup.Column(6).LogicalReader<uint>().ReadAll   n |> Array.map float32
      let bid     = rowGroup.Column(7).LogicalReader<float>().ReadAll  n |> Array.map float32
      let askSize = rowGroup.Column(9).LogicalReader<uint>().ReadAll   n |> Array.map float32
      let ask     = rowGroup.Column(10).LogicalReader<float>().ReadAll n |> Array.map float32
      d, Map.empty
           .Add("Size", size)
           .Add("Price", price)
           .Add("BidSize", bidSize)
           .Add("Bid", bid)
           .Add("AskSize", askSize)
           .Add("Ask", ask))
    |> Map.ofSeq
  let SPLIT = 0.8
  let TAKE = int (SPLIT * float dataMap.Count)
  let trainDates = dataMap |> Map.keys |> Seq.sort |> Seq.take TAKE
  let testDates  = dataMap |> Map.keys |> Seq.sort |> Seq.skip TAKE
  let trainData = trainDates |> Seq.map (fun d -> dataMap[d]) |> Seq.toArray
  let testData  = testDates  |> Seq.map (fun d -> dataMap[d]) |> Seq.toArray
  let refs = trainData |> Seq.head |> Map.keys |> Array.ofSeq
  let pop = NextGen.genLevel1 refs |> NextGen.nextGen
  //pop.Length |> printfn "%A"
  trainData |> PSeq.iter (fun d ->
    printfn $"{d}"
    for individual in pop do
      //try
        let ssa = compile individual
        eval { Refs = d } ssa |> ignore
      //with _ -> printfn $"failed: {individual}")
      )