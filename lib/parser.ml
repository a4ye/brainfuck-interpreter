type pos = Tokenizer.pos

type instr =
  | MoveR of pos
  | MoveL of pos
  | Inc
  | Dec
  | Put
  | Read
  | Loop of pos * instr list

let parse tokens =
  let rec go tokens acc stack =
    match tokens with
    | [] -> (
        match stack with
        | [] -> Ok (List.rev acc)
        | (_, bracket_pos) :: _ ->
            Error Tokenizer.{ msg = "unmatched '['"; pos = Some bracket_pos })
    | { Tokenizer.kind = Tokenizer.TStartLoop; pos } :: rest ->
        go rest [] ((acc, pos) :: stack)
    | { Tokenizer.kind = Tokenizer.TEndLoop; pos } :: rest -> (
        match stack with
        | [] -> Error Tokenizer.{ msg = "unmatched ']'"; pos = Some pos }
        | (outer, bracket_pos) :: stack' ->
            go rest (Loop (bracket_pos, List.rev acc) :: outer) stack')
    | tok :: rest ->
        let instr =
          match tok.Tokenizer.kind with
          | Tokenizer.TMoveR -> MoveR tok.Tokenizer.pos
          | Tokenizer.TMoveL -> MoveL tok.Tokenizer.pos
          | Tokenizer.TInc -> Inc
          | Tokenizer.TDec -> Dec
          | Tokenizer.TPut -> Put
          | Tokenizer.TRead -> Read
          | _ -> assert false
        in
        go rest (instr :: acc) stack
  in
  go tokens [] []
