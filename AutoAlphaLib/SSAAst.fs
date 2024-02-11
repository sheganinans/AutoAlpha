module AutoAlphaLib.SSAAst

open AutoAlphaLib.Ast

type Bank = int

type SSAAst =
  | Bank  of Bank
  | Ref   of string
  | Const of float32
  | UnaryFn   of {| Fn :   UnaryFn;              A : Bank           |}
  | BinaryFn  of {| Fn :  BinaryFn;              A : Bank; B : Bank |}
  | Math2Fn   of {| Fn :   Math2Fn; F : float32; A : Bank; B : Bank |}
  | AggFn     of {| Fn :     AggFn; N :  uint32; A : Bank           |}
  | Agg2Fn    of {| Fn :    Agg2Fn; N :  uint32; A : Bank; B : Bank |}

  member this.Banks : Bank Set =
    match this with
    | Bank b -> Set.singleton b
    | Ref _ | Const _ -> Set.empty
    |   UnaryFn f -> f.A |> Set.singleton
    |  BinaryFn f -> [|f.A; f.B|] |> Set.ofArray
    |   Math2Fn f -> [|f.A; f.B|] |> Set.ofArray
    |     AggFn f -> f.A |> Set.singleton
    |    Agg2Fn f -> [|f.A; f.B|] |> Set.ofArray
  
  member this.MapBank (fn : Bank -> Bank) : SSAAst =
    match this with
    | Ref r -> Ref r
    | Const c -> Const c
    | Bank b -> Bank (fn b)
    |   UnaryFn f ->   UnaryFn {| f with A = fn f.A             |}
    |  BinaryFn f ->  BinaryFn {| f with A = fn f.A; B = fn f.B |}
    |   Math2Fn f ->   Math2Fn {| f with A = fn f.A; B = fn f.B |}
    |     AggFn f ->     AggFn {| f with A = fn f.A             |}
    |    Agg2Fn f ->    Agg2Fn {| f with A = fn f.A; B = fn f.B |}

type SSANode = Bank * SSAAst

type SSA = SSANode []

type UsageNode =
  | ScopeEnd of Bank
  | Assignment of SSANode

type Usage = UsageNode []

let step1 (xs : SSA) : SSA =
  xs |> Array.fold
    (fun (acc, m) (c, x) ->
      match m |> Map.tryFind x with
      | None -> ((c, x) :: acc, m.Add (x, c))
      | Some cx -> ((c, Bank cx) :: acc, m))
    ([], Map.empty)
  |> fst
  |> Array.ofList
  |> Array.rev

let step2 (xs : SSA) : SSA =
  let m =
    xs
    |> Array.map (function | c, Bank x -> Some (c, x) | _ -> None)
    |> Array.choose id
    |> Map.ofArray
  let rec subst (r : Bank) : Bank = match m |> Map.tryFind r with | Some s -> s | None -> r
  xs |> Array.map (fun (c, x) -> c, x.MapBank subst)

let step3 (xs : SSA) : SSA =
  let referenced = xs |> Array.map (fun x -> (snd x).Banks) |> Set.unionMany
  xs |> Array.filter (fun (c, _) -> c < 0 || referenced.Contains c) 

let contains (r : Bank) (xs : Bank Set []) : bool =
  let mutable ret = false
  let mutable i = 0
  let mutable breaker = false
  while not breaker do
    if xs.Length = 0 then breaker <- true else
      if       i = xs.Length - 1 then breaker <- true
      if xs[i] |> Set.contains r then breaker <- true; ret <- true
      i <- i + 1
  ret
  
let scopeAnalysis (ssa : SSA) : Usage =
  let banks = ssa |> Array.map (fun x -> (snd x).Banks)
  ([|0..ssa.Length-1|], ssa)
  ||> Array.fold2
    (fun (live : Bank Set, acc) i (c,x) ->
      let dead =
        live
        |> Set.map (fun l -> if banks[i+1..banks.Length-1] |> contains l then None else Some l)
        |> Seq.choose id
        |> Set.ofSeq
      ( c |> live.Add |> Set.filter (not << dead.Contains)
      , (dead |> Set.toList |> List.map UsageNode.ScopeEnd) @ UsageNode.Assignment (c,x) :: acc
      ))
    (Set.empty, [])
  |> snd  
  |> Array.ofList
  |> Array.rev

let registerAlloc (us : Usage) : SSA =
  let mutable maxBanks = 0
  let mutable liveBanks : Map<int, Bank> = Map.empty
  
  let getBank (b : Bank) = liveBanks |> Map.findKey (fun _ v -> v = b)  
  let remBank (b : Bank) = liveBanks <- liveBanks |> Map.filter (fun _ v -> v <> b)
  
  let nextBank (b : Bank) : int =
    if liveBanks.Count = maxBanks then  
      liveBanks <- liveBanks.Add (maxBanks, b)
      maxBanks <- maxBanks + 1
      maxBanks - 1
    else
      let i = ([|0..maxBanks-1|] |> Array.filter (not << liveBanks.Keys.Contains))[0]
      liveBanks <- liveBanks.Add (i, b)
      i

  us
  |> Array.fold
    (fun acc x ->
      match x with
      | ScopeEnd c -> remBank c; acc
      | Assignment (c, x) ->
        let banks = x.Banks |> Set.map (fun r -> r, getBank r) |> Map.ofSeq
        ((if c < 0 then c else nextBank c), x.MapBank (fun b -> banks[b])) :: acc)
    []
  |> Array.ofList
  |> Array.rev