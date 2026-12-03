let cookie () =
  match Sys.getenv_opt "AOC_COOKIE_2026" with
  | Some c -> c
  | None -> failwith "No AOC_COOKIE_2026 env var"
