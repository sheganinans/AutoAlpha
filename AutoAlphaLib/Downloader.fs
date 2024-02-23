module AutoAlphaLib.Downloader

open System
open System.IO

open System.Threading
open FSharp.Collections.ParallelSeq

open Amazon.Runtime
open Amazon.S3
open Amazon.S3.Model

let stock_bucket = Environment.GetEnvironmentVariable "STOCK_BUCKET"

let listReq = ListObjectsV2Request ()
listReq.BucketName <- stock_bucket

let config = AmazonS3Config()
config.ServiceURL <- Environment.GetEnvironmentVariable "S3_ENDPOINT"

let accessKey = Environment.GetEnvironmentVariable "WASABI_KEY"
let secretKey = Environment.GetEnvironmentVariable "WASABI_SECRET"

let credentials = BasicAWSCredentials (accessKey, secretKey)

let client = new AmazonS3Client (credentials, config)


let download () =
  let tickers = File.ReadAllLines "/home/jinn/src/AutoAlpha/AutoAlpha/tickers.txt" |> Array.filter (fun x -> x <> "")

  let dates = [|0..(4*30)|] |> Array.map (fun i -> DateTime(2022,1,1).AddDays(i).ToString("yyyy-MM-dd"))

  tickers |> PSeq.iter (fun ticker ->
    printfn $"{ticker}"
    async {
      for date in dates do
        let downloadReq = GetObjectRequest ()
        downloadReq.BucketName <- stock_bucket
        downloadReq.Key <- $"{ticker}/{date}.parquet.lz4"
        if not (Directory.Exists $"./full_data/{ticker}") then Directory.CreateDirectory $"./full_data/{ticker}" |> ignore
        try
          let! rsp = downloadReq |> client.GetObjectAsync |> Async.AwaitTask
          do! rsp.WriteResponseStreamToFileAsync
                ( filePath= $"./full_data/{downloadReq.Key}"
                , append=false
                , cancellationToken=CancellationToken.None
                ) |> Async.AwaitTask
        with _ -> ()
    } |> Async.RunSynchronously)
