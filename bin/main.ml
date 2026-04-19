let () =
  match Brainfuck_interpreter.Tokenizer.read_file "brainfuck/inc5.bf" with
  | Ok contents -> print_endline contents
  | Error msg ->
      Printf.eprintf "Error: %s\n" msg;
      exit 1
