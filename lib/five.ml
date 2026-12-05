module Res = Set.Make (String)

exception Stop of Res.t

let apply value = function
  | [ x ] ->
      value |> int_of_string |> ( * ) 10 |> ( + ) (Utils.int x) |> string_of_int
  | [ '*'; x ] -> value |> int_of_string |> ( * ) (Utils.int x) |> string_of_int
  | [ '/'; x ] ->
      value |> int_of_string |> fun a -> a / Utils.int x |> string_of_int
  | [ x; '-'; '>'; y ] ->
      value |> String.replace_all ~sub:(String.make 1 x) ~by:(String.make 1 y)
  | [ 'o'; 'c'; 't' ] -> value |> int_of_string |> Printf.sprintf "%o"
  | [ 'b'; 'k'; 's'; 'p' ] ->
      value |> int_of_string |> fun a -> a / 10 |> string_of_int
  | _ -> raise @@ Invalid_argument "hui"

class answer lines =
  object (self)
    inherit Utils.solver lines

    method private perebor buttons ?(guard = fun value x -> x) signal =
      let process_one value =
        List.map (fun b -> b |> apply value |> guard value) buttons
      in
      let rec loop values depth =
        let new_values =
          values |> Res.to_list |> List.map process_one |> List.flatten
          |> Res.of_list
        in
        if signal values new_values depth then raise @@ Stop new_values
        else loop new_values (depth + 1)
      in
      try loop Res.(empty |> add "0") 1 with Stop s -> s

    val buttons =
      lines |> List.hd |> String.split_on_char ' '
      |> List.map (fun s ->
          s |> String.drop_first 1 |> String.drop_last 1 |> String.to_seq
          |> List.of_seq)

    method first () =
      let vals = self#perebor buttons (fun v n d -> d = 3) in
      Res.fold (fun s acc -> acc + int_of_string s) vals 0

    method second () =
      let vals =
        self#perebor buttons
          (fun v n d -> Res.(cardinal v = cardinal n))
          ~guard:(fun value x -> if String.length x > 4 then value else x)
      in
      Res.fold (fun s acc -> acc + int_of_string s) vals 0
  end
