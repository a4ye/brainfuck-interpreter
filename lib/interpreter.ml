type state = { mem : int array; mutable ptr : int }

let ( let* ) = Result.bind

(*Memory values will overflow if it exceeds the limit*)
let set_mem st v = st.mem.(st.ptr) <- ((v mod 256) + 256) mod 256
let get_mem st = st.mem.(st.ptr)

(*Pointer out of bounds will error*)
let move_right st pos =
  if st.ptr + 1 >= Array.length st.mem then
    Error Tokenizer.{ msg = "pointer moved out of bounds"; pos = Some pos }
  else Ok (st.ptr <- st.ptr + 1)

let move_left st pos =
  if st.ptr = 0 then
    Error Tokenizer.{ msg = "pointer moved out of bounds"; pos = Some pos }
  else Ok (st.ptr <- st.ptr - 1)

let rec eval_block st ast =
  match ast with
  | [] -> Ok ()
  | Parser.MoveR pos :: rest ->
      let* () = move_right st pos in
      eval_block st rest
  | Parser.MoveL pos :: rest ->
      let* () = move_left st pos in
      eval_block st rest
  | Parser.Inc :: rest ->
      set_mem st (get_mem st + 1);
      eval_block st rest
  | Parser.Dec :: rest ->
      set_mem st (get_mem st - 1);
      eval_block st rest
  | Parser.Put :: rest ->
      print_char (Char.chr (get_mem st));
      eval_block st rest
  | Parser.Read :: rest ->
      let c = try input_char stdin with End_of_file -> '\000' in
      set_mem st (Char.code c);
      eval_block st rest
  | Parser.Loop (_, body) :: rest ->
      let rec run () =
        if get_mem st = 0 then Ok ()
        else
          let* () = eval_block st body in
          run ()
      in
      let* () = run () in
      eval_block st rest
