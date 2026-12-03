open Cmdliner
open Cmdliner.Term.Syntax

let day =
  let name = "DAY" in
  let doc = "The $(docv) number" in
  let arg_info = Arg.info ~doc ~docv:name [] in
  Subterm.pos name Arg.(required & pos 0 (some int) None & arg_info)

let year =
  let arg_info =
    Arg.info ~docs:"COMMON OPTIONS" ~docv:"YEAR" ~doc:"$(docv) for challenge"
      [ "y"; "year" ]
  in
  Subterm.opt Arg.(value & opt int 2026 & arg_info)
