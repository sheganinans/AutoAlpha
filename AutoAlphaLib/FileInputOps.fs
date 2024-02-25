module AutoAlphaLib.FileInputOps

open System
open System.IO

open FSharp.Collections.ParallelSeq
open K4os.Compression.LZ4.Streams
open ParquetSharp

open Smoosh.Encoder
open Smoosh.Decoder

type Refs = Map<string, float32 []>
type RefsByDate = Map<DateTime, Refs>
type TickerData = Map<string, RefsByDate>

let readData () =
  let dec = mkDecoder<TickerData> ()
  File.ReadAllBytes "/home/jinn/src/AutoAlpha/AutoAlpha/data.smoosh" |> dec

let saveData (data : TickerData) =
  let enc = mkEncoder<TickerData> ()
  use fs = new FileStream ("./data.smoosh", FileMode.Create, FileAccess.Write)
  enc data |> Seq.iter fs.WriteByte
  fs.Flush ()

let toMinutely (f : string) =
  use source = LZ4Stream.Decode (File.OpenRead f)
  use ms = new MemoryStream ()
  source.CopyTo ms
  use file = new ParquetFileReader (ms)
  use rowGroup = file.RowGroup 0
  let n = int rowGroup.MetaData.NumRows
  let timeOfTrade = rowGroup.Column(0).LogicalReader<DateTime>().ReadAll n
  let timeWithIdx =
    timeOfTrade
    |> Array.zip [|0..timeOfTrade.Length-1|]
    |> Array.filter (fun (_, x) -> x.TimeOfDay >= TimeSpan (9, 30, 0) && x.TimeOfDay < TimeSpan (16, 0, 0))
    |> Array.groupBy (fun (_, x) -> x.Hour, x.Minute)
    |> Array.map snd
  let d =
    let ds = ((f.Split '/' |> Array.last).Split('.')[0]).Split '-'
    DateTime (int ds[0], int ds[1], int ds[2])

  if timeWithIdx.Length = 0 then None
  else
    let size    = rowGroup.Column(2 ).LogicalReader<uint >().ReadAll n |> Array.map float32
    let price   = rowGroup.Column(4 ).LogicalReader<float>().ReadAll n |> Array.map float32
    let bidSize = rowGroup.Column(6 ).LogicalReader<uint >().ReadAll n |> Array.map float32
    let bid     = rowGroup.Column(7 ).LogicalReader<float>().ReadAll n |> Array.map float32
    let askSize = rowGroup.Column(9 ).LogicalReader<uint >().ReadAll n |> Array.map float32
    let ask     = rowGroup.Column(10).LogicalReader<float>().ReadAll n |> Array.map float32
    let lastTime = timeWithIdx |> Array.last |> Array.last |> snd
    let n = (TimeSpan (lastTime.Hour, lastTime.Hour, lastTime.Minute) - TimeSpan (9, 30, 0)).TotalMinutes |> int
    
    let counts           = Array.create n 0f
    let volumes          = Array.create n 0f
    let sizeAvg          = Array.create n 0f
    let avgPrices        = Array.create n 0f
    let bidSizeSums      = Array.create n 0f
    let bidSizeAvgs      = Array.create n 0f
    let bidPriceDiff     = Array.create n 0f
    let askSizeSums      = Array.create n 0f
    let askSizeAvgs      = Array.create n 0f
    let askPriceDiff     = Array.create n 0f
    let spreadAvgs       = Array.create n 0f
    let minMaxDiff       = Array.create n 0f
    let priceChange      = Array.create n 0f
    let volumeChange     = Array.create n 0f
    let spreadDelta      = Array.create n 0f
    let priceVolatility  = Array.create n 0f
    let volumeVolatility = Array.create n 0f
    let priceVolumeTrend = Array.create n 0f
    let minMaxAccel      = Array.create n 0f
    let priceAccel       = Array.create n 0f
    let volumeAccel      = Array.create n 0f
    let minMaxMomentum   = Array.create n 0f
    let priceMomentum    = Array.create n 0f
    let volumeMomentum   = Array.create n 0f
    let priceVolumeMomen = Array.create n 0f
    
    let mutable currTime = TimeSpan (9, 30, 0)
    let mutable i = 0
    let noPrev () =
      avgPrices[0]  <- float32 price[0]
      spreadAvgs[0] <- float32 (ask[0] - bid[0])
    let prev (j : int) =
      avgPrices[j]  <- avgPrices[j-1]
      spreadAvgs[j] <- spreadAvgs[j-1]
    for j=0 to n-1 do
      // HACK: missing data???
      if i = timeWithIdx.Length then prev j
      else
        let row = timeWithIdx[i]
        let fstIdx, _ = row[0]
        let lastIdx, last = row[row.Length-1]
        let sizes    =    size[fstIdx..lastIdx]
        let prices   =   price[fstIdx..lastIdx]
        let bidSizes = bidSize[fstIdx..lastIdx]
        let bids     =     bid[fstIdx..lastIdx]
        let askSizes = askSize[fstIdx..lastIdx]
        let asks     =     ask[fstIdx..lastIdx]
        if last.Hour = currTime.Hours && last.Minute = currTime.Minutes then
          i <- i + 1
          counts[j]           <- lastIdx - fstIdx |> float32
          volumes[j]          <- sizes |> Array.sum |> float32
          sizeAvg[j]          <- sizes |> Array.average |> float32
          avgPrices[j]        <- prices |> Array.average |> float32
          bidSizeSums[j]      <- bidSizes |> Array.sum |> float32
          bidSizeAvgs[j]      <- bidSizes |> Array.map float |> Array.average |> float32
          bidPriceDiff[j]     <- (prices, bids) ||> Array.map2 (fun p b -> p - b) |> Array.average |> float32
          askSizeSums[j]      <- askSizes |> Array.sum |> float32
          askSizeAvgs[j]      <- askSizes |> Array.map float |> Array.average |> float32
          askPriceDiff[j]     <- (prices, asks) ||> Array.map2 (fun p a -> a - p) |> Array.average |> float32
          spreadAvgs[j]       <- (asks, bids) ||> Array.map2 (fun a b -> a - b) |> Array.average |> float32
          minMaxDiff[j]       <- let min = prices |> Array.min in ((prices |> Array.max) - min) / min |> float32
          priceChange[j]      <- (prices[0] - prices[prices.Length-1]) / prices[prices.Length-1]
          volumeChange[j]     <- (sizes[0] - sizes[sizes.Length-1]) / sizes[sizes.Length-1]
          spreadDelta[j]      <- (asks[0] - bids[0]) - (asks[asks.Length-1] - bids[bids.Length-1])
          priceVolatility[j]  <- (prices |> Array.map (fun p -> p - avgPrices[j]) |> Array.map (fun p -> p * p) |> Array.sum) / float32 prices.Length
          volumeVolatility[j] <- (sizes |> Array.map (fun p -> p - volumes[j]) |> Array.map (fun p -> p * p) |> Array.sum) / float32 sizes.Length
          priceVolumeTrend[j] <- priceChange[j] * volumeChange[j]
          if j <> 0 then
            minMaxAccel[j]      <- minMaxDiff[j] - minMaxDiff[j-1]
            priceAccel[j]       <- priceChange[j] - priceChange[j-1]
            volumeAccel[j]      <- volumeChange[j] - volumeChange[j-1]
            minMaxMomentum[j]   <- minMaxDiff[j] - minMaxDiff[j-1]
            priceMomentum[j]    <- priceChange[j] - priceChange[j-1]
            volumeMomentum[j]   <- volumeAccel[j] - volumeAccel[j-1]
            priceVolumeMomen[j] <- priceMomentum[j] * volumeMomentum[j]
        else if j = 0 then noPrev () else prev j
        currTime <- currTime.Add (TimeSpan (0, 1, 0))
    
    Some
      ( d
      , Map.empty
        .Add("Counts", counts)
        .Add("Volumes", volumes)
        .Add("AvgPrices", avgPrices)
        .Add("BidSizeSums", bidSizeSums)
        .Add("BidSizeAvgs", bidSizeAvgs)
        .Add("BidPriceDiff", bidPriceDiff)
        .Add("AskSizeSums", askSizeSums)
        .Add("AskSizeAvgs", askSizeAvgs)
        .Add("AskPriceDiff", askPriceDiff)
        .Add("SpreadAvgs", spreadAvgs)
        .Add("MinMaxDiff", minMaxDiff)
        .Add("PriceChange", priceChange)
        .Add("VolumeChange", volumeChange)
        .Add("SpreadDelta", spreadDelta)
        .Add("PriceVolatility", priceVolatility)
        .Add("VolumeVolatility", volumeVolatility)
        .Add("PriceVolumeTrend", priceVolumeTrend)
        .Add("MinMaxAccel", minMaxAccel)
        .Add("PriceAccel", priceAccel)
        .Add("VolumeAccel", volumeAccel)
        .Add("MinMaxMomentum", minMaxMomentum)
        .Add("PriceMomentum", priceMomentum)
        .Add("VolumeMomentum", volumeMomentum)
        .Add("PriceVolumeMomentum", priceVolumeMomen)
      )

let readFiles (root : string) : TickerData =
  Directory.GetDirectories root
  |> PSeq.map (fun folder ->
    printfn $"{folder}"
    let files = folder |> Directory.GetFiles |> Array.filter (fun f -> f.EndsWith ".parquet.lz4")
    let ticker = folder.Split('/') |> Array.last
    let data = files |> Array.map toMinutely
    ticker, data |> Seq.choose id |> Map.ofSeq)
  |> Map.ofSeq
