open Cmdliner

type 'a t = { term : 'a Term.t; opts : string list; args : string list }

let const x = { term = Term.const x; opts = []; args = [] }

let ( $ ) f x =
  {
    term = Term.(f.term $ x.term);
    opts = f.opts @ x.opts;
    args = f.args @ x.args;
  }

let format_flag_names = function
  | [] -> ""
  | name :: _ ->
      let prefix = if String.length name = 1 then "-" else "--" in
      "[$(b," ^ prefix ^ name ^ ")]"

let flag ?(in_synopsis = false) ?docs ~doc names =
  let arg_info = Arg.info ?docs ~doc names in
  let term = Arg.(value & flag & arg_info) in
  let opts = if in_synopsis then [ format_flag_names names ] else [] in
  { term; opts; args = [] }

let opt ?(in_synopsis = false) ?(label = "") arg =
  let opts = if in_synopsis && label <> "" then [ label ] else [] in
  { term = arg; opts; args = [] }

let pos ?(req = true) label arg =
  let formatted =
    if req then "$(i," ^ label ^ ")" else "[$(i," ^ label ^ ")]"
  in
  { term = arg; opts = []; args = [ formatted ] }
