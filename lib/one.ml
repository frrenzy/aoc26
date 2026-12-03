module Things = Maps.CounterMake (Int)

class answer lines =
  object (self)
    inherit Utils.solver lines

    val sorted_parts =
      lines |> List.map int_of_string |> Things.count_of_list |> Things.bindings
      |> List.sort (fun a b -> snd a - snd b)

    method private work (picker : (int * int) list -> (int * int) list) =
      sorted_parts |> picker |> List.map fst |> Lists.product

    method first () =
      let taker l = Lists.slice_from (List.length l - 3) l in
      self#work taker

    method second () =
      let taker = List.take 3 in
      self#work taker
  end
