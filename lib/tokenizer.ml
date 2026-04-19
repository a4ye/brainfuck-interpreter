type token_kind =
  | TMoveL
  | TMoveR
  | TInc
  | TDec
  | TRead
  | TPut
  | TStartLoop
  | TEndLoop

type pos = { line : int; col : int }

type token = { kind : token_kind; pos : pos }

type error = { msg : string; pos : pos option }

let read_file filename =
  try Ok (In_channel.with_open_bin filename In_channel.input_all)
  with Sys_error msg ->
    Error { msg = "could not read file " ^ filename ^ ": " ^ msg; pos = None }

let tokenize file_contents =
  let tokens = ref [] in
  let line = ref 1 in
  let col = ref 1 in
  String.iter
    (fun c ->
      (match c with
      | '>' -> tokens := { kind = TMoveR; pos = { line = !line; col = !col } } :: !tokens
      | '<' -> tokens := { kind = TMoveL; pos = { line = !line; col = !col } } :: !tokens
      | '+' -> tokens := { kind = TInc;   pos = { line = !line; col = !col } } :: !tokens
      | '-' -> tokens := { kind = TDec;   pos = { line = !line; col = !col } } :: !tokens
      | '.' -> tokens := { kind = TPut;   pos = { line = !line; col = !col } } :: !tokens
      | ',' -> tokens := { kind = TRead;  pos = { line = !line; col = !col } } :: !tokens
      | '[' -> tokens := { kind = TStartLoop; pos = { line = !line; col = !col } } :: !tokens
      | ']' -> tokens := { kind = TEndLoop;   pos = { line = !line; col = !col } } :: !tokens
      | _ -> ());
      if c = '\n' then (line := !line + 1; col := 1)
      else col := !col + 1)
    file_contents;
  List.rev !tokens
