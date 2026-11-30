module Lists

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
