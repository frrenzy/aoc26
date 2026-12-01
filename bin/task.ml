let () =
  match Array.length Sys.argv with
  | 1 -> failwith "no task number given"
  | 2 -> (
      match int_of_string_opt Sys.argv.(1) with
      | Some number -> Advent.Task.get_task 2026 number
      | None -> failwith "NaN")
  | _ -> failwith "too much"
