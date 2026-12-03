open Cmdliner
open Cmdliner.Term.Syntax
open Advent.Cli

let gem_cmd =
  Advent.Cli.Subcmd.group "aoc_tool" ~doc:"Main CLI tool"
    [ Run.cmd; Get.cmd; Send.cmd ]

let main () = Cmd.eval' gem_cmd
let () = if !Sys.interactive then () else exit (main ())
