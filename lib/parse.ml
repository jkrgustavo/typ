
let parse_string (src : string) : (Ast.program, string) result =
  let lexbuf = Lexing.from_string src in
  try Ok (Parser.program Lexer.token lexbuf) with
  | Lexer.Lex_error msg ->
      let pos = lexbuf.Lexing.lex_curr_p in
      Error (Printf.sprintf "Lex error at line %d, col %d: %s"
        pos.pos_lnum (pos.pos_cnum - pos.pos_bol + 1) msg)
  | Parser.Error ->
      let pos = lexbuf.Lexing.lex_curr_p in
      Error (Printf.sprintf "Syntax error at line %d, col %d"
        pos.pos_lnum (pos.pos_cnum - pos.pos_bol + 1))
;;
