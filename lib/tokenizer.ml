type token =
  | TMoveL
  | TMoveR
  | TInc
  | TDec
  | TRead
  | TPut
  | TStartLoop
  | TEndLoop

let read_file filename =
  try Ok (In_channel.with_open_bin filename In_channel.input_all)
  with Sys_error msg -> Error ("could not read file " ^ filename ^ ": " ^ msg)

let tokenize file_contents =
  let tokens = ref [] in
  for i = 0 to String.length file_contents - 1 do
    match file_contents.[i] with
    | '>' -> tokens := TMoveR :: !tokens
    | '<' -> tokens := TMoveL :: !tokens
    | '+' -> tokens := TInc :: !tokens
    | '-' -> tokens := TDec :: !tokens
    | '.' -> tokens := TPut :: !tokens
    | ',' -> tokens := TRead :: !tokens
    | '[' -> tokens := TStartLoop :: !tokens
    | ']' -> tokens := TEndLoop :: !tokens
    | _ -> () (*Skip any character that is not an operator*)
  done;
  List.rev !tokens
