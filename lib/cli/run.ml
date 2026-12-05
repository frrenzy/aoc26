open Cmdliner
open Cmdliner.Term.Syntax
open Common

let runner =
  object (self)
    method private get_solver (lines : string list) : int -> Utils.solver =
      function
      | 1 -> new One.answer lines
      | 2 -> new Two.answer lines
      | 4 -> new Four.answer lines
      | 5 -> new Five.answer lines
      | _ -> failwith "no such task"

    method run year day is_test =
      let data =
        match is_test with
        | true -> File.read_lines_test day
        | false -> File.read_lines day
      in
      let solver = self#get_solver data day in
      print_endline @@ "first: " ^ string_of_int @@ solver#first ();
      print_endline @@ "second: " ^ string_of_int @@ solver#second ();
      Cmd.Exit.ok
  end

let arg_name = "DAY"
let args = "$(i," ^ arg_name ^ ")"
let opt_name = "TEST"
let opt_short = "t"
let opt_long = "test"
let opts = "[$(b,-" ^ opt_short ^ ", --" ^ opt_long ^ ")]"

let is_test =
  let doc = "Should it run against test file" in
  Subterm.flag ~in_synopsis:true ~doc [ "t"; "test" ]

let cmd =
  let doc = "Run task to see results" in
  let description =
    "Executes solutions against real test input. Input should be stored in \
     ./inputs/$(i,DAY).txt"
  in
  let man = [ `S Manpage.s_description; `P description ] in
  Subcmd.make "run" ~doc ~man Subterm.(const runner#run $ year $ day $ is_test)
