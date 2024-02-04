open System.IO
open AutoAlphaLib.Evolution
open FSharp.Collections.ParallelSeq
open Plotly.NET
open Smoosh.Encoder
open Smoosh.Decoder



let saveData () =
  let data = readFiles "/home/jinn/src/AutoAlpha/full_data" [|"FB"; "AAPL"|]
  let enc = mkEncoder<TickerData> ()
  printfn "writing data..."
  File.WriteAllBytes ("./data.smoosh", enc data |> Array.ofSeq)
  printfn "done"

//saveData ()

let readData () =
  let dec = mkDecoder<TickerData> ()
  File.ReadAllBytes "./data.smoosh" |> dec

readData()["FB"] |> Seq.iter (fun kv -> printfn $"{kv.Key} {kv.Value.Count}")

let viz () = 
  readFiles "/home/jinn/src/AutoAlpha/full_data" [|"FB"; "AAPL"|]
  |> PSeq.iter (fun kv ->
    let ticker = kv.Key
    let data = kv.Value
    if not (Directory.Exists $"./charts/{ticker}") then Directory.CreateDirectory $"./charts/{ticker}" |> ignore
    data |> Seq.iter (fun kv ->
      let date = kv.Key
      let refs = kv.Value
      if refs.Count <> 0 then
        let l = refs |> Seq.head |> _.Value |> Seq.length
        refs
        |> Seq.map (fun kv -> Chart.Line([|0uL..l-1uL|], kv.Value, Name = kv.Key))
        |> Chart.SingleStack (Pattern = StyleParam.LayoutGridPattern.Coupled)
        |> Chart.withTitle $"{ticker} {date}"
        |> Chart.withSize (Width = 1500, Height = 1000)
        |> Chart.saveHtml $"./charts/{ticker}/%04i{date.Year}-%02i{date.Month}-%02i{date.Day}.html"))