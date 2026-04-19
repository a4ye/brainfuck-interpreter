type token = MoveL | MoveR | Inc | Dec | Read | Put | StartLoop | EndLoop

let read_file filename =
  try Ok (In_channel.with_open_bin filename In_channel.input_all)
  with Sys_error msg -> Error ("could not read file " ^ filename ^ ": " ^ msg)

let tokenize file_contents =
  let tokens = ref [] in
  for i = 0 to String.length file_contents - 1 do
    match file_contents.[i] with
    | '>' -> tokens := MoveR :: !tokens
    | '<' -> tokens := MoveL :: !tokens
    | '+' -> tokens := Inc :: !tokens
    | '-' -> tokens := Dec :: !tokens
    | '.' -> tokens := Put :: !tokens
    | ',' -> tokens := Read :: !tokens
    | '[' -> tokens := StartLoop :: !tokens
    | ']' -> tokens := EndLoop :: !tokens
    | _ -> () (*Skip any character that is not an operator*)
  done;
  List.rev !tokens
