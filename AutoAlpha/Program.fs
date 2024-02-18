open System
open System.Collections.Concurrent
open System.IO
open AutoAlphaLib
open AutoAlphaLib.Evolution
open AutoAlphaLib.SSAEval
open FSharp.Collections.ParallelSeq
open Plotly.NET
open Smoosh.Encoder
open Smoosh.Decoder

let readData () =
  let dec = mkDecoder<TickerData> ()
  File.ReadAllBytes "/home/jinn/src/AutoAlpha/AutoAlpha/data.smoosh" |> dec
  
let saveData (data : TickerData) =
  let enc = mkEncoder<TickerData> ()
  File.WriteAllBytes ("./data.smoosh", (enc data |> Array.ofSeq))

type Data =
  {
    Date : DateTime
    Refs : Refs
  }

type TrainTestSplit =
  {
    Ticker : string
    Train : Data []
    Test  : Data []
  }
  
type ReturnByHorizon =
  {
    Horizon : int
    Ticker : string
    Train : Map<DateTime, float32 []>
    Test  : Map<DateTime, float32 []>
  }

type EvalRes =  
  {
    Ast: Ast.Ast
    Date: DateTime
    Ticker: string
    Corrs: Map<int,float32>
  }

let trainTestSplit (data : TickerData) : TrainTestSplit pseq =
  data |> PSeq.map (fun kv ->
    let ticker = kv.Key
    let data = kv.Value
    if not (Directory.Exists $"./charts/{ticker}") then Directory.CreateDirectory $"./charts/{ticker}" |> ignore
    let SPLIT_PERC = 0.8
    let SPLIT = int (SPLIT_PERC * float data.Count)
    let trainDates = data |> Map.keys |> Seq.sort |> Seq.take SPLIT |> Seq.toArray
    let testDates  = data |> Map.keys |> Seq.sort |> Seq.skip SPLIT |> Seq.toArray
    let trainData = trainDates |> Array.map (fun d -> d, data[d])
    let testData  =  testDates |> Array.map (fun d -> d, data[d])
    {
      Ticker = ticker
      Train = trainData |> Array.map (fun (date, refs) -> { Date = date; Refs = refs })
      Test  =  testData |> Array.map (fun (date, refs) -> { Date = date; Refs = refs })
    })

let toHorizon (horizon : int) (refs : Refs) : float32 [] =
  refs["AvgPrices"]
  |> Array.windowed horizon
  |> Array.map (fun r -> (r[horizon-1] - r[0]) / r[0])

let toCorr (a : float32 []) (b : float32 []) : float32 =
  let a, b = Array.zip a b |> Array.skipWhile (fun (a,b) -> Single.IsNaN a || Single.IsNaN b) |> Array.unzip
  if a.Length = 0 then nanf else ArraySegmentUtils.pearsons (ArraySegment a) (ArraySegment b)

let toRefs (data: TickerData) : string [] =
  data |> Seq.head |> _.Value |> Seq.head |> _.Value |> Map.keys |> Array.ofSeq

let retsByHorizon (horizons : int []) (trainTestSplit : TrainTestSplit []) =
  horizons |> PSeq.collect (fun h ->
    trainTestSplit |> Array.map (fun tts ->
      (tts.Ticker, h),
      {
        Ticker = tts.Ticker
        Horizon = h 
        Train = tts.Train |> Array.map (fun d -> d.Date, toHorizon h d.Refs) |> Map.ofArray
        Test  = tts.Test  |> Array.map (fun d -> d.Date, toHorizon h d.Refs) |> Map.ofArray
      }))
  |> Map.ofSeq

// let train () =
//   let data = readData ()
//   let refs = toRefs data
//   let pop = NextGen.genLevel1 refs
//   let trainTestSplit = trainTestSplit data |> Array.ofSeq
//   let horizons = NextGen._horizons
//   let rets = retsByHorizon horizons trainTestSplit
//   let dataByTicker = trainTestSplit |> Array.groupBy _.Ticker |> Map.ofArray
//   let ssas = pop |> Array.mapi (fun i c -> i, SSAEval.compile c)
//
//   dataByTicker |> PSeq.collect (fun kv ->
//     let ticker, trainTestSplits = kv.Key, kv.Value
//     printfn $"eval: {ticker}"
//     ssas |> Array.collect (fun (i, ssa) ->
//       trainTestSplits |> Array.collect (fun tts ->
//         tts.Train |> Array.map (fun data ->
//           let len = data |> _.Refs |> Seq.head |> _.Value.Length
//           let res = SSAEval.eval len {Refs = data.Refs} ssa
//           {
//             Ticker = tts.Ticker
//             Date = data.Date
//             Ast = pop[i]
//             Corrs =
//               horizons
//               |> Array.map (fun h -> h, toCorr res rets[tts.Ticker, h].Train[data.Date])
//               |> Map.ofArray
//           }))))

type EvalResMap = Map<string * DateTime, EvalRes>

let train_old () =
  let data = readData ()
  let refs = data |> Seq.head |> _.Value |> Seq.head |> _.Value |> Map.keys |> Array.ofSeq
  let pop = NextGen.genLevel1 refs
  let enc = mkEncoder<EvalRes [] []> ()

  let prog = SSASetEval.compile pop
  // let m = (prog |> Array.map fst |> Array.max) + 1
  // let r = (prog |> Array.map fst |> Array.filter (fun x -> x < 0) |> Array.map abs |> Array.max)
  // printfn $"l: {prog.Length}, m: {m}, r: {r}"
  //
  // File.WriteAllText ("./prog.txt", $"""{prog |> Array.map (fun (a, b) -> $"{a} <- {b}") |> String.concat "\n"}""")
  // printfn "start!"
  //
  data |> PSeq.iter (fun kv ->
    let ticker = kv.Key
    let data = kv.Value
    if not (Directory.Exists $"./charts/{ticker}") then Directory.CreateDirectory $"./charts/{ticker}" |> ignore
    let SPLIT = 0.8
    let TAKE = int (SPLIT * float data.Count)
    let trainDates = data |> Map.keys |> Seq.sort |> Seq.take TAKE |> Seq.toArray
    //let testDates  = data |> Map.keys |> Seq.sort |> Seq.skip TAKE |> Seq.toArray
    let trainData = trainDates |> Array.map (fun d -> d, data[d])
    //let testData = testDates |> Array.map (fun d -> d, data[d])
    let retHorizons = NextGen._horizons
    let trainRets =
      trainData |> Array.map (fun (d, data) ->
        let prices = data["AvgPrices"]
        d,
        (retHorizons |> Array.map (fun h ->
          h, prices |> Array.windowed h |> Array.map (fun r -> (r[h-1] - r[0]) / r[0])))
        |> Map.ofArray) |> Map.ofArray
    printfn $"eval: {ticker}"
    let res =
      trainData |> Array.map (fun d ->
        let date, data = d
        let res = SSASetEval.eval (data |> Seq.head |> _.Value.Length) {Refs = data} prog
        res |> Array.mapi (fun i r ->
          {
            Ticker = ticker
            Date = date
            Ast = pop[i]
            Corrs = retHorizons |> Array.map (fun h ->
              let hs = trainRets[date].[h]
              h, toCorr (r |> Array.take hs.Length) hs) |> Map.ofArray
          }))
    File.WriteAllBytes ($"./train_eval_res/{ticker}.smoosh", enc res |> Array.ofSeq))

//train_old ()

type EvalResAvgs =
  { Key : Ast.Ast * int; Value: float32 []; Avg : float32 }

let eval_stats () =
  let dec = mkDecoder<EvalRes [] []> ()
  let res =
    Directory.EnumerateFiles "./train_eval_res"
    |> PSeq.collect (fun file ->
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
      if vs.Length < 100 then None else Some { Key = k; Value = vs; Avg = vs |> Array.average })
    |> PSeq.choose id
    |> PSeq.filter (fun x -> abs x.Avg > 0.1f)
    |> Array.ofSeq
  
  // res
  // |> PSeq.groupBy (_.Key >> snd)
  // |> PSeq.map (fun (k, v) -> k, v |> Seq.map (_.Avg >> abs) |> Seq.average)
  // |> Seq.sortByDescending snd
  // |> Seq.iter (fun (k, v) -> printfn $"{k}: {v}")
  
  let encAst = mkEncoder<EvalResAvgs []> ()
  File.WriteAllBytes ("./train_eval_res.smoosh", encAst res |> Array.ofSeq)
  
  // res
  // |> PSeq.iter (fun x ->
  //   let ast, i = x.Key
  //   Chart.Histogram x.Value
  //   |> Chart.withTitle $"{i}s"
  //   |> Chart.saveHtml $"./train_charts/%0.5f{x.Avg}-{i}-{ast}.html")

//eval_stats ()

let vizEvalRes () =
  let dec = mkDecoder<EvalResAvgs []> ()
  let res = File.ReadAllBytes "./train_eval_res.smoosh" |> dec |> Array.sortByDescending _.Avg
  let data = readData()["AAPL"] |> Map.toArray |> Array.sortByDescending fst
  let TAKE = float data.Length * 0.8 |> int
  let train = data |> Array.take TAKE
  for day, ctx in train do
    if not (Directory.Exists $"./aapl_charts_gen1/%04i{day.Year}-%02i{day.Month}-%02i{day.Day}")
    then Directory.CreateDirectory $"./aapl_charts_gen1/%04i{day.Year}-%02i{day.Month}-%02i{day.Day}" |> ignore
    let eval = eval ctx["AvgPrices"].Length {Refs = ctx}
    let trainRets =
      data |> Array.map (fun (d, data) ->
        let prices = data["AvgPrices"]
        d,
        (NextGen._horizons |> Array.map (fun h ->
          h, prices |> Array.windowed h |> Array.map (fun r -> (r[h-1] - r[0]) / r[0])))
        |> Map.ofArray) |> Map.ofArray
    for res in res do
      let price = ctx["AvgPrices"]
      let retAtHorizon = trainRets[day].[snd res.Key]
      let eval_res = eval (res |> (_.Key >> fst >> compile))        
      [ Chart.Line ([|1..price.Length|], price, Name="price")
        Chart.Line ([|1..retAtHorizon.Length|], retAtHorizon, Name= $"ret {snd res.Key}")
        Chart.Line ([|1..eval_res.Length|], eval_res, Name= $"%0.4f{res.Avg} {snd res.Key} {fst res.Key}")
      ]
      |> Chart.SingleStack (Pattern = StyleParam.LayoutGridPattern.Coupled)
      |> Chart.saveHtml $"./aapl_charts_gen1/%04i{day.Year}-%02i{day.Month}-%02i{day.Day}/%0.4f{res.Avg}-{snd res.Key}-{fst res.Key}.html"

//vizEvalRes ()

type MicroEvalRes =  
  {
    AstIdx : uint32
    Corrs: Map<uint16,float32>
  }


let nextGen () : unit =
  let data = readData ()
  let dec = mkDecoder<EvalResAvgs []> ()
  let res = File.ReadAllBytes "./train_eval_res.smoosh" |> dec |> Array.filter (fun x -> x.Avg > 0.25f)
  let pop = NextGen.nextGen (res |> Array.map (_.Key >> fst)) |> Array.ofSeq
  let enc = mkEncoder<MicroEvalRes []> ()
  printfn $"{pop.Length}"
  let prog = pop |> Array.map compile
  data |> PSeq.iter (fun kv ->
    let ticker = kv.Key
    let data = kv.Value
    if not (Directory.Exists $"./charts/{ticker}") then Directory.CreateDirectory $"./charts/{ticker}" |> ignore
    let SPLIT = 0.8
    let TAKE = int (SPLIT * float data.Count)
    let trainDates = data |> Map.keys |> Seq.sort |> Seq.take TAKE |> Seq.toArray
    //let testDates  = data |> Map.keys |> Seq.sort |> Seq.skip TAKE |> Seq.toArray
    let trainData = trainDates |> Array.map (fun d -> d, data[d])
    //let testData = testDates |> Array.map (fun d -> d, data[d])
    let retHorizons = NextGen._horizons
    let trainRets =
      trainData |> Array.map (fun (d, data) ->
        let prices = data["AvgPrices"]
        d,
        (retHorizons |> Array.map (fun h ->
          h, prices |> Array.windowed h |> Array.map (fun r -> (r[h-1] - r[0]) / r[0])))
        |> Map.ofArray) |> Map.ofArray
    printfn $"eval: {ticker}"
    let root = $"./train_eval_res_gen2/{ticker}"
    if not (Directory.Exists root) then Directory.CreateDirectory root |> ignore
    trainData |> Array.iter (fun d ->
      let date, data = d
      let filePath = $"{root}/%04i{date.Year}-%02i{date.Month}-%02i{date.Day}.smoosh"
      if not (File.Exists filePath) then
        let len = data |> Seq.head |> _.Value.Length
        let res =
          prog |> Array.mapi (fun i p ->
            let res = eval len {Refs = data} p
            {
              AstIdx = uint32 i
              Corrs = retHorizons |> Array.map (fun h ->
                let hs = trainRets[date].[h]
                uint16 h, toCorr (res |> Array.take hs.Length) hs) |> Map.ofArray
            })
        File.WriteAllBytes (filePath, enc res |> Array.ofSeq)
        printfn $"{filePath} written."))
  
//nextGen ()

let nextGen2 () =
  let data = readData ()
  let dec = mkDecoder<EvalResAvgs []> ()
  let res = File.ReadAllBytes "/home/jinn/src/AutoAlpha/AutoAlpha/train_eval_res.smoosh" |> dec |> Array.filter (fun x -> x.Avg > 0.25f)
  let pop = NextGen.nextGen (res |> Array.map (_.Key >> fst)) |> Array.ofSeq
  printfn $"{pop.Length}"
  let progs = pop
  let returnsByHorizon =
    data |> PSeq.map (fun kv ->
      let ticker = kv.Key
      let data = kv.Value
      let SPLIT = 0.8
      let TAKE = int (SPLIT * float data.Count)
      let trainDates = data |> Map.keys |> Seq.sort |> Seq.take TAKE |> Seq.toArray
      let trainData = trainDates |> Array.map (fun d -> d, data[d])
      (ticker
      , trainData |> Array.map (fun (d, data) ->
          let prices = data["AvgPrices"]
          d,
          (NextGen._horizons |> Array.map (fun h ->
            h, prices |> Array.windowed h |> Array.map (fun r -> (r[h-1] - r[0]) / r[0])))
          |> Map.ofArray) |> Map.ofArray
      ))
      |> Seq.toArray
  printfn $"returnsByHorizon: {returnsByHorizon.Length}"
  progs |> PSeq.iter (fun prog ->
    printfn $"{prog}"
    let ssa = compile prog
    let res =
      data |> Seq.collect (fun kv ->
        let ticker = kv.Key
        let data = kv.Value
        let SPLIT = 0.8
        let TAKE = int (SPLIT * float data.Count)
        let trainDates = data |> Map.keys |> Seq.sort |> Seq.take TAKE |> Seq.toArray
        let refsByDay = kv.Value
        let trainRets = returnsByHorizon |> Array.find (fun (t, _) -> t = ticker) |> snd
        trainDates |> Seq.map (fun date ->
          let refs = refsByDay[date]
          let len = refs |> Seq.head |> _.Value.Length
          let res = eval len {Refs = refs} ssa
          let trainRets = trainRets[date]
          {|
            Corrs = NextGen._horizons |> Array.map (fun h ->
              let hs = trainRets[h]
              h, toCorr (res |> Array.take hs.Length) hs) |> Map.ofArray
          |})) |> Array.ofSeq
    NextGen._horizons |> Array.iter (fun h ->
      let res = res |> Array.map (_.Corrs[h])
      let avg = res |> Array.average
      if avg > 0.25f then
        let fileName = $"./2nd_charts/{avg}-{h}-{prog}.html"
        printfn $"writing {fileName}!"
        Chart.Histogram res
        |> Chart.withTitle $"{prog}"
        |> Chart.saveHtml fileName))

nextGen2 ()

let evalNextGen () =
  let res =
    File.ReadAllBytes "./train_eval_res.smoosh"
    |> mkDecoder<EvalResAvgs []> ()
    |> Array.filter (fun x -> x.Avg > 0.25f)
  printfn "pop"
  let pop = NextGen.nextGen (res |> Array.map (_.Key >> fst)) |> Array.ofSeq
  let dec = mkDecoder<MicroEvalRes []> ()
  let res =
    Directory.GetDirectories "./train_eval_res_gen2" |> Array.map (fun dir ->
      printfn $"{dir}"
      Directory.GetFiles dir |> PSeq.map (fun file ->
        printfn $"{file}"
        File.ReadAllBytes file) |> Array.ofSeq) 
  ()
  // [|0..pop.Length-1|] |> PSeq.iter (fun idx ->
  //   printfn $"{pop[idx]}"
  //   let res = res |> Array.collect (fun r -> r |> Array.map (fun r -> r[idx])) |> Array.map _.Corrs
  //   for h in NextGen._horizons do
  //     let xs = res |> Array.map (fun m -> m[uint16 h])
  //     let avg = Array.average xs
  //     if avg > 0.24f then
  //       Chart.Histogram xs
  //       |> Chart.withTitle $"{pop[int idx]}"
  //       |> Chart.saveHtml $"./2nd_charts/{avg}-{h}-{pop[int idx]}.html")

//evalNextGen ()