exception Found of int

class answer lines =
  object (self)
    inherit Utils.solver lines

    method private split w ls =
      let splitted =
        List.fold_left
          (fun acc el ->
            let first = List.hd acc in
            match List.length first with
            | x when x = w -> [ el ] :: acc
            | _ -> (el :: first) :: List.tl acc)
          [ [] ] ls
      in
      (Lists.pad '?' w @@ List.hd splitted) :: List.tl splitted

    method private get_code_length line =
      let checker ls =
        match List.find_opt (( <> ) '?') ls with
        | None -> true
        | Some c -> Lists.every (fun c' -> c' = c || c' = '?') ls
      in
      let rec loop cur =
        match
          line |> self#split cur |> Lists.transpose |> Lists.every checker
        with
        | true -> raise @@ Found cur
        | false -> loop (cur + 1)
      in
      try loop 1 with Found l -> l

    method first () =
      lines |> List.map Lists.of_string
      |> List.map self#get_code_length
      |> Lists.sum

    method second () =
      lines |> String.concat "" |> Lists.of_string |> self#get_code_length
  end
