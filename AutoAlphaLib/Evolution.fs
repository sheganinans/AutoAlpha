module AutoAlphaLib.Evolution

open System
open System.IO

open FSharp.Collections.ParallelSeq

open AutoAlphaLib.Ast
open AutoAlphaLib.FeatureElimination
open Smoosh.Encoder
open Smoosh.Decoder

//let refs = data |> Seq.head |> _.Value |> Seq.head |> _.Value |> Map.keys |> Array.ofSeq

open FileInputOps

type Ctx =
  {
    Run  : DateTime
    Id   : Guid
    Gen  : int
    Data : TickerData
    Refs : string []
    Pop  : Ast []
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
  

// let eliteDec = mkDecoder<Elite []> ()
// let fullInfo = File.ReadAllBytes "/home/jinn/src/AutoAlpha/AutoAlpha/2nd_elite.smoosh" |> eliteDec
// let fullInfoFor58 = fullInfo |> Array.filter (fun x -> x.Horizon = 58)
// let m = fullInfoFor58 |> Array.map (fun i -> i.Ast, i.Mode) |> Map.ofArray
// let elite = fullInfoFor58 |> Array.sortByDescending _.Mode |> Array.map _.Ast

let returnsByHorizon =
  readData () |> PSeq.map (fun kv ->
    let ticker = kv.Key
    let data = kv.Value
    let SPLIT = 0.8
    let TAKE = int (SPLIT * float data.Count)
    let trainDates = data |> Map.keys |> Seq.sort |> Seq.take TAKE |> Seq.toArray
    let trainData = trainDates |> Array.map (fun d -> d, data[d])
    ( ticker
    , trainData |> Array.map (fun (d, data) ->
        let prices = data["AvgPrices"]
        d,
        (NextGen._horizons |> Array.map (fun h ->
          h, prices |> Array.windowed h |> Array.map (fun r -> (r[h-1] - r[0]) / r[0])))
        |> Map.ofArray) |> Map.ofArray
    ))
    |> Seq.toArray

let run () =
  let data = readData () |> Map.filter (fun _ v -> v |> Seq.length > 0)
  let refs = data |> Seq.head |> _.Value |> Seq.head |> _.Value |> Map.keys |> Array.ofSeq
  let trainData =
    data |> Seq.map (fun kv ->
      let ticker = kv.Key
      let data = kv.Value
      let SPLIT = 0.8
      let TAKE = int (SPLIT * float data.Count)
      let trainDates = data |> Map.keys |> Seq.sort |> Seq.take TAKE |> Seq.toArray
      let trainRets = returnsByHorizon |> Array.find (fun (t, _) -> t = ticker) |> snd
      let trainData = trainDates |> Array.map (fun d -> d, data[d]) |> Map.ofArray
      {| Ticker = ticker; Rets = trainRets; Refs = trainData |})

  let step (ctx : Ctx) =
    let pop = ctx.Pop
    let start = DateTime.Now
    let mutable acc = []
    pop |> Seq.iteri (fun i prog ->
      if i <> 0 then
        let perc = 100. * (float i / float pop.Length)
        let timeLeftEstimate = (DateTime.Now - start) * ((100. - perc) / perc)
        do printfn $"{timeLeftEstimate}: {prog}"
      let ssa = SSAEval.compile prog
      let res =
        trainData |> PSeq.collect (fun kv ->
          let trainRets = kv.Rets
          let refsByDay = kv.Refs
          refsByDay |> Seq.map (fun kv ->
            let refs = kv.Value
            let len = refs |> Seq.head |> _.Value.Length
            let res = SSAEval.eval len {Refs = refs} ssa
            let trainRets = trainRets[kv.Key]
            {|
              Corrs = NextGen._horizons |> Array.map (fun h ->
                let hs = trainRets[h]
                h, toCorr (res |> Array.take hs.Length) hs) |> Map.ofArray
            |})) |> Array.ofSeq
      NextGen._horizons |> Array.iter (fun h ->
        let res = res |> Array.map (_.Corrs[h])
        let mode = res |> modeWithTolerance 0.001
        if mode > 0.25f && mode <= 1f then
          let fileName = $"{mode}-{h}-{prog}"
          printfn $"writing {fileName}!"
          acc <- { Ast = prog; Horizon = h; Mode = mode } :: acc))
    let eliteEnc = mkEncoder<Elite []> ()
    File.WriteAllBytes ($"./%03i{ctx.Gen}_elite.smoosh", acc |> Array.ofList |> eliteEnc |> Array.ofSeq)
    acc |> Array.ofList
  let pop = NextGen.genLevel1 refs
  let ctx =
    {
      Run  = DateTime.Now
      Id   = Guid.NewGuid ()
      Gen  = 0
      Data = data
      Refs = refs
      Pop  = pop
    }
  step ctx
