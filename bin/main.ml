open Brainfuck_interpreter

let ( let* ) = Result.bind

let red s = "\027[1;31m" ^ s ^ "\027[0m"
let blue s = "\027[34m" ^ s ^ "\027[0m"
let bold s = "\027[1m" ^ s ^ "\027[0m"

let get_source_line source line_num =
  let lines = String.split_on_char '\n' source in
  if line_num >= 1 && line_num <= List.length lines then
    Some (List.nth lines (line_num - 1))
  else None

let format_error source filename (err : Tokenizer.error) =
  Printf.eprintf "%s %s\n" (red "error:") (bold err.msg);
  match err.pos with
  | None -> ()
  | Some { Tokenizer.line; col } ->
      let line_num_str = string_of_int line in
      let pad = String.make (String.length line_num_str) ' ' in
      Printf.eprintf " %s %s:%d:%d\n" (blue "-->") filename line col;
      Printf.eprintf " %s %s\n" pad (blue "|");
      (match get_source_line source line with
      | Some src_line ->
          Printf.eprintf "%s %s %s\n" (blue line_num_str) (blue "|") src_line;
          Printf.eprintf " %s %s %s%s\n" pad (blue "|") (String.make (col - 1) ' ') (red "^")
      | None -> ())

let () =
  if Array.length Sys.argv < 2 then (
    prerr_endline "Usage: ./program <file.bf>";
    exit 1);
  let filename = Sys.argv.(1) in
  match Tokenizer.read_file filename with
  | Error err ->
      Printf.eprintf "%s %s\n" (red "error:") (bold err.msg);
      exit 1
  | Ok contents ->
      let tokens = Tokenizer.tokenize contents in
      let result =
        let* ast = Parser.parse tokens in
        let st = Interpreter.{ mem = Array.make 30000 0; ptr = 0 } in
        Interpreter.eval_block st ast
      in
      (match result with
      | Ok () -> ()
      | Error err ->
          format_error contents filename err;
          exit 1)
