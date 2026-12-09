module Commons

open System
open FSharpPlus

let SplitBy (splitter: string) (line: string) : string array =
  line.Split(splitter.ToCharArray(), StringSplitOptions.RemoveEmptyEntries)

let Lines = SplitBy "\n"

let IsNumber (str: string) : bool =
  not (String.IsNullOrEmpty str) && Seq.forall Char.IsDigit str

let rec Permutations (items: 'T list) : seq<'T list> =
  seq {
    match items with
    | [] -> yield []
    | _ ->
      for i, item in List.indexed items do
        let rest = List.deleteAt i items

        for p in Permutations rest do
          yield item :: p
  }

let Repeat n f =
  Seq.init n (fun _ -> f) |> Seq.fold (>>) id

let ApplyForever (fn: 'a -> 'a) (input: 'a) : 'a seq =
  input
  |> Seq.unfold (fun state ->
    let next = fn state
    Some(next, next))

let ExistsAny (values: 'a seq) (source: 'a seq) : bool =
  source |> Seq.exists (fun n -> Seq.contains n values)

let GroupMap f g v =
  Seq.groupBy f v |> Seq.map (fun (k, vs) -> k, Seq.map g vs)

let inline (|Scan|_|) format input = trySscanf format input
