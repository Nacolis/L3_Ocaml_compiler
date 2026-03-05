open Lexing

let read_line filename line_num =
  let ic = open_in filename in
  let rec read_nth n =
    if n = line_num then
      let line = input_line ic in
      close_in ic;
      line
    else
      (ignore (input_line ic); read_nth (n + 1))
  in
  try read_nth 1
  with End_of_file -> (close_in ic; "")

let err_with_context msg pos filename =
  let line = read_line filename pos.pos_lnum in
  let col = pos.pos_cnum - pos.pos_bol in
  Printf.eprintf "Error on line %d col %d: %s\n"
    pos.pos_lnum col msg ;
  if line <> "" then begin
    Printf.eprintf "%s\n" line;
    Printf.eprintf "%s^\n" (String.make col ' ')
  end;
  exit 1

let () =
  if (Array.length Sys.argv) != 2 then begin
      Printf.eprintf "Usage: %s <file>\n" Sys.argv.(0) ;
      exit 1
    end;
  let filename = Sys.argv.(1) in
  let f = open_in filename in
  let buf = Lexing.from_channel f in
  buf.lex_curr_p <- { buf.lex_curr_p with pos_fname = filename };
  try
    let parsed = Parser.prog Lexer.token buf in
    close_in f ;
    let ast = Semantics.analyze parsed in
    let asm = Compiler.compile ast in
    Mips.emit Stdlib.stdout asm
  with
  | Lexer.Error c ->
     err_with_context (Printf.sprintf "unrecognized character '%c'" c) 
       (Lexing.lexeme_start_p buf) filename
  | Parser.Error ->
     let pos = Lexing.lexeme_start_p buf in
     let msg = 
       if pos.pos_cnum = pos.pos_bol then
         "syntax error: expected a program starting with 'function'"
       else
         Printf.sprintf "syntax error: unexpected '%s'" (Lexing.lexeme buf)
     in
     err_with_context msg pos filename
  | Semantics.Error (msg, pos) ->
     err_with_context msg pos filename
