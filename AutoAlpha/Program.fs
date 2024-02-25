open System
open System.IO

open FSharp.Collections.ParallelSeq
open Smoosh.Encoder
open Smoosh.Decoder

open AutoAlphaLib
open AutoAlphaLib.FeatureElimination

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
  

// let dec = mkDecoder<EvalResAvgs []> ()
// let res = File.ReadAllBytes "/home/jinn/src/AutoAlpha/AutoAlpha/train_eval_res.smoosh" |> dec |> Array.filter (fun x -> x.Mode > 0.25f)
// let uniqPop = res |> Array.map (_.Key >> fst) |> Set.ofArray
//nextGen2 uniqPop

Evolution.run () |> Array.iter (printfn "%A")
