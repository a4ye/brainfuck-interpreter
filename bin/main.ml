open Brainfuck_interpreter

let ( let* ) = Result.bind

let () =
  if Array.length Sys.argv < 2 then (
    prerr_endline "Usage: ./program <file.bf>";
    exit 1);
  let filename = Sys.argv.(1) in
  let result =
    let* contents = Tokenizer.read_file filename in
    let tokens = Tokenizer.tokenize contents in
    let* ast = Parser.parse tokens in
    let st = Interpreter.{ mem = Array.make 30000 0; ptr = 0 } in
    Interpreter.eval_block st ast
  in
  match result with
  | Ok () -> ()
  | Error msg ->
      prerr_endline ("Error: " ^ msg);
      exit 1
