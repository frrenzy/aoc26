module Things = Map.Make (Int)

class answer lines =
  object (self)
    val sorted_parts =
      let changer = function None -> Some 1 | Some x -> Some (x + 1) in
      let folder map thing = Things.update thing changer map in
      lines |> List.map int_of_string
      |> List.fold_left folder Things.empty
      |> Things.bindings
      |> List.sort (fun a b -> snd a - snd b)

    method private work (picker : (int * int) list -> (int * int) list) =
      sorted_parts |> picker |> List.map fst |> Lists.product

    method first =
      let taker l = Lists.slice_from (List.length l - 3) l in
      self#work taker

    method second =
      let taker = List.take 3 in
      self#work taker
  end
