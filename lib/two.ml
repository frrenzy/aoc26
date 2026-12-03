module Prog = Maps.CounterMake (Char)

let codes =
  Prog.(
    empty |> add 'r' 1 |> add 'o' 2 |> add 'y' 3 |> add 'g' 4 |> add 'b' 5
    |> add 'v' 6)

type window = { res : int; prev : char }
type cmds = { res : (char * int) list; prev : char }

class answer lines =
  object (self)
    inherit Utils.solver lines
    val chars = lines |> List.hd |> String.to_seq |> List.of_seq

    method private distance cur dest =
      let cur' = Prog.find cur codes in
      let dest' = Prog.find dest codes in
      let rem = (dest' - cur' + 6) mod 6 in
      rem + ((6 - rem) / 6 * 6)

    method first () =
      let folder ({ res; prev } : window) c : window =
        { res = res + self#distance prev c; prev = c }
      in
      let window = chars |> List.fold_left folder { res = 0; prev = 'r' } in
      window.res

    method second () =
      let cmds = Prog.count_of_list chars in
      let comparator c a b =
        self#distance c (fst a) - self#distance c (fst b)
      in
      let rec loop res prev map =
        match Prog.cardinal map with
        | 0 -> res
        | _ ->
            let m = map |> Prog.bindings |> Lists.max @@ comparator prev in
            let new_res =
              res + self#distance prev (fst m) + ((snd m - 1) * 6)
            in
            loop new_res (fst m) (Prog.remove (fst m) map)
      in
      loop 0 'r' cmds
  end
