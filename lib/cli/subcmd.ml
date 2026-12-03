open Cmdliner

type 'a t = { cmd : 'a Cmd.t; entry : Manpage.block }

let make name ~doc ?version ?(man = []) (st : 'a Subterm.t) =
  let suffix = String.concat " " (st.opts @ st.args) in
  let entry_label =
    if suffix = "" then "$(b," ^ name ^ ")" else "$(b," ^ name ^ ") " ^ suffix
  in
  let synopsis = if suffix = "" then "$(cmd)" else "$(cmd) " ^ suffix in
  let sub_man = `S Manpage.s_synopsis :: `P synopsis :: man in
  let info = Cmd.info name ~docs:Manpage.s_none ~doc ?version ~man:sub_man in
  { cmd = Cmd.v info st.term; entry = `I (entry_label, doc ^ ".") }

let group name ~doc ?version ?(man = []) subcmds =
  let entries = List.map (fun s -> s.entry) subcmds in
  let cmds = List.map (fun s -> s.cmd) subcmds in
  let full_man =
    `S Manpage.s_synopsis :: `P "$(cmd) $(i,COMMAND) …" :: `S Manpage.s_commands
    :: entries
    @ man
  in
  let info = Cmd.info name ~doc ?version ~man:full_man in
  Cmd.group info cmds

(* --- Common Options --- *)

(* type common = { verbose : bool; quiet : bool; config : string option } *)

(* let common_opts = *)
(*   let docs = "COMMON OPTIONS" in *)
(*   let verbose = *)
(*     Subterm.flag ~docs [ "v"; "verbose" ] ~doc:"Enable verbose output." *)
(*   in *)
(*   let quiet = *)
(*     Subterm.flag ~docs [ "q"; "quiet" ] ~doc:"Suppress non-error output." *)
(*   in *)
(*   let config = *)
(*     let arg_info = *)
(*       Arg.info ~docs ~docv:"FILE" ~doc:"Path to configuration file." *)
(*         [ "c"; "config" ] *)
(*     in *)
(*     Subterm.opt Arg.(value & opt (some string) None & arg_info) *)
(*   in *)
(*   let make verbose quiet config = { verbose; quiet; config } in *)
(*   Subterm.(const make $ verbose $ quiet $ config) *)

(* (* --- Subcommands --- *) *)
(**)
(* let init_cmd = *)
(*   let force = *)
(*     Subterm.flag ~in_synopsis:true [ "f"; "force" ] *)
(*       ~doc:"Overwrite existing files." *)
(*   in *)
(*   let run common force = *)
(*     Printf.printf "Running init (verbose=%b, force=%b)\n" common.verbose force *)
(*   in *)
(*   Subcmd.make "init" ~doc:"Initialize a new project" *)
(*     Subterm.(const run $ common_opts $ force) *)
(**)
(* let build_cmd = *)
(*   let jobs = *)
(*     let info = *)
(*       Arg.info [ "j"; "jobs" ] ~docv:"N" ~doc:"Number of parallel jobs." *)
(*     in *)
(*     Subterm.opt ~in_synopsis:true ~label:"[$(b,-j) $(i,N)]" *)
(*       Arg.(value & opt int 4 & info) *)
(*   in *)
(*   let target = *)
(*     let info = Arg.info [] ~docv:"TARGET" ~doc:"Build target." in *)
(*     Subterm.pos "TARGET" Arg.(required & pos 0 (some string) None & info) *)
(*   in *)
(*   let run common jobs target = *)
(*     let cfg = match common.config with Some c -> c | None -> "none" in *)
(*     Printf.printf "Building %s with %d jobs (verbose=%b, config=%s)\n" target *)
(*       jobs common.verbose cfg *)
(*   in *)
(*   Subcmd.make "build" ~doc:"Build the specified target" *)
(*     Subterm.(const run $ common_opts $ jobs $ target) *)
(**)
(* (* --- Main CLI Entry Point --- *) *)
(**)
(* let main_cmd = *)
(*   Subcmd.group "mytool" ~version:"1.0.0" *)
(*     ~doc:"Example CLI without [OPTION]… in manpages" [ init_cmd; build_cmd ] *)
(**)
(* let () = exit (Cmd.eval main_cmd) *)
