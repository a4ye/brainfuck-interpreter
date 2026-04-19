type instr = MoveR | MoveL | Inc | Dec | Put | Read | Loop of instr list

let ( let* ) = Result.bind

let rec parse_block tokens =
  match tokens with
  | [] -> Ok ([], [])
  | Tokenizer.TEndLoop :: _ -> Ok ([], tokens)
  | Tokenizer.TMoveR :: rest ->
      let* parsed, rem = parse_block rest in
      Ok (MoveR :: parsed, rem)
  | Tokenizer.TMoveL :: rest ->
      let* parsed, rem = parse_block rest in
      Ok (MoveL :: parsed, rem)
  | Tokenizer.TInc :: rest ->
      let* prog, rem = parse_block rest in
      Ok (Inc :: prog, rem)
  | Tokenizer.TDec :: rest ->
      let* prog, rem = parse_block rest in
      Ok (Dec :: prog, rem)
  | Tokenizer.TPut :: rest ->
      let* prog, rem = parse_block rest in
      Ok (Put :: prog, rem)
  | Tokenizer.TRead :: rest ->
      let* prog, rem = parse_block rest in
      Ok (Read :: prog, rem)
  | Tokenizer.TStartLoop :: rest -> (
      let* body, rem1 = parse_block rest in
      match rem1 with
      | Tokenizer.TEndLoop :: rem2 ->
          let* parsed, rem3 = parse_block rem2 in
          Ok (Loop body :: parsed, rem3)
      | [] -> Error "unmatched ["
      | _ -> Error "internal parser error")

let parse tokens =
  let* parsed, rem = parse_block tokens in
  match rem with
  | [] -> Ok parsed
  | Tokenizer.TEndLoop :: _ -> Error "unmatched ]"
  | _ -> Error "internal parser error"
