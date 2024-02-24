open System
open System.IO
open AutoAlphaLib
open AutoAlphaLib.Evolution
open AutoAlphaLib.SSAEval
open FSharp.Collections.ParallelSeq
open Plotly.NET
open Smoosh.Encoder
open Smoosh.Decoder

//Downloader.download ()

//readFiles "/home/jinn/src/AutoAlpha/AutoAlpha/full_data" |> saveData

  
type EvalRes =  
  {
    Ast: Ast.Ast
    Date: DateTime
    Ticker: string
    Corrs: Map<int,float32>
  }

type EvalResAvgs =
  { Key : Ast.Ast * int; Value: float32 []; Mode : float32 }

let eval_stats () =
  let dec = mkDecoder<EvalRes [] []> ()
  let res =
    // TODO: rewrite to avoid groupby
    Directory.EnumerateFiles "./train_eval_res" |> Seq.take 5 |> PSeq.collect (fun file ->
      printfn $"{file}"
      let res = File.ReadAllBytes file |> dec
      [|
        for expr in res do
          let corrs = expr |> Array.map _.Corrs
          for h in NextGen._horizons do
            yield (expr[0].Ast, h), corrs |> Array.map (fun c -> c[h]) |> Array.filter (fun n -> not (Single.IsNaN n || Single.IsInfinity n))
      |])
    |> PSeq.groupBy fst
    |> PSeq.map (fun (k, vs) ->
      let vs = vs |> Seq.map snd |> Array.ofSeq |> Array.collect id
      if vs.Length < 100 then None else Some { Key = k; Value = vs; Mode = vs |> modeWithTolerance 0.001 })
    |> PSeq.choose id
    //|> PSeq.filter (fun x -> abs x.Mode > 0.1f)
    |> Array.ofSeq
  
  res |> Array.iter (fun x -> printfn $"{x.Key}: {x.Mode}")
  
  let encAst = mkEncoder<EvalResAvgs []> ()
  File.WriteAllBytes ("./train_eval_res.smoosh", encAst res |> Array.ofSeq)
  
//eval_stats ()

let nextGen2 (prevPop : Ast.Ast Set) =
  let data = readData ()
  let prevPop = prevPop |> Set.toArray
  let pop = prevPop |> NextGen.nextGen |> Set.ofSeq |> Set.toArray
  printfn $"{pop.Length}"
  let returnsByHorizon =
    data |> PSeq.map (fun kv ->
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
  let data =
    data |> Seq.map (fun kv ->
      let ticker = kv.Key
      let data = kv.Value
      let SPLIT = 0.8
      let TAKE = int (SPLIT * float data.Count)
      let trainDates = data |> Map.keys |> Seq.sort |> Seq.take TAKE |> Seq.toArray
      let trainRets = returnsByHorizon |> Array.find (fun (t, _) -> t = ticker) |> snd
      let trainData = trainDates |> Array.map (fun d -> d, data[d]) |> Map.ofArray
      {| Ticker = ticker; Rets = trainRets; Refs = trainData |})
  printfn $"returnsByHorizon: {returnsByHorizon.Length}"
  let start = DateTime.Now
  let mutable acc = []
  pop |> Seq.iteri (fun i prog ->
    if i <> 0 then
      let perc = 100. * (float i / float pop.Length)
      let timeLeftEstimate = (DateTime.Now - start) * ((100. - perc) / perc)
      do printfn $"{timeLeftEstimate}: {prog}"
    let ssa = compile prog
    let res =
      data |> PSeq.collect (fun kv ->
        let trainRets = kv.Rets
        let refsByDay = kv.Refs
        refsByDay |> Seq.map (fun kv ->
          let refs = kv.Value
          let len = refs |> Seq.head |> _.Value.Length
          let res = eval len {Refs = refs} ssa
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
  File.WriteAllBytes ("./2nd_elite.smoosh", acc |> Array.ofList |> eliteEnc |> Array.ofSeq)  

let dec = mkDecoder<EvalResAvgs []> ()
let res = File.ReadAllBytes "/home/jinn/src/AutoAlpha/AutoAlpha/train_eval_res.smoosh" |> dec |> Array.filter (fun x -> x.Mode > 0.25f)
let uniqPop = res |> Array.map (_.Key >> fst) |> Set.ofArray
nextGen2 uniqPop
