type instr = MoveR | MoveL | Inc | Dec | Put | Read | Loop of instr list

let parse tokens =
  let rec go tokens acc stack =
    match tokens with
    | [] -> (
        match stack with [] -> Ok (List.rev acc) | _ -> Error "unmatched [")
    | Tokenizer.TStartLoop :: rest -> go rest [] (acc :: stack)
    | Tokenizer.TEndLoop :: rest -> (
        match stack with
        | [] -> Error "unmatched ]"
        | outer :: stack' -> go rest (Loop (List.rev acc) :: outer) stack')
    | tok :: rest ->
        let instr =
          match tok with
          | Tokenizer.TMoveR -> MoveR
          | Tokenizer.TMoveL -> MoveL
          | Tokenizer.TInc -> Inc
          | Tokenizer.TDec -> Dec
          | Tokenizer.TPut -> Put
          | Tokenizer.TRead -> Read
          | _ -> assert false
        in
        go rest (instr :: acc) stack
  in
  go tokens [] []
