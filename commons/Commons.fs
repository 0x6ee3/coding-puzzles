module Commons

let SplitBy (splitter: string) (line: string) : string array =
  line.Split(splitter.ToCharArray(), System.StringSplitOptions.RemoveEmptyEntries)

let Lines = SplitBy "\n"

let IsNumber (str: string) : bool =
  not (System.String.IsNullOrEmpty str) && Seq.forall System.Char.IsDigit str

let rec Permutations (items: 'T list) : seq<'T list> =
  seq {
    match items with
    | [] -> yield []
    | _ ->
      for i, item in List.indexed items do
        let rest = List.removeAt i items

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
