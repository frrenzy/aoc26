let () =
  let lines = Advent.File.read_lines 1 in
  let result = new Advent.One.answer lines in
  print_endline @@ "first: " ^ string_of_int @@ result#first;
  print_endline @@ "second: " ^ string_of_int @@ result#second
