{
    open Parser

    exception Lex_error of string
}


let white  = [' ' '\t' '\r']+
let digit  = ['0'-'9']
let int    = digit+
let float  = digit+ '.' digit+
let lident = ['a'-'z' '_'] ['a'-'z' 'A'-'Z' '0'-'9' '_']*
let uident = ['A'-'Z'] ['a'-'z' 'A'-'Z' '0'-'9' '_']*

rule token = parse
    | white           { token lexbuf }  (* skip and recurse *)
    | '\n'            { Lexing.new_line lexbuf; token lexbuf } (* track line #*)
    | "//" [^ '\n']*  { token lexbuf }  (* line comment *)

    (* keywords, should come before lident *)
    | "type"  { TYPE }
    | "fn"    { FN }
    | "let"   { LET }
    | "if"    { IF }
    | "then"  { THEN }
    | "else"  { ELSE }
    | "true"  { BOOL true }
    | "false" { BOOL false }
    | "match" { MATCH }
    | "with"  { WITH }

    (* multi-char operators before single-char*)
    | "->"    { ARROW }
    | "=>"    { FAT_ARROW }
    | ";;"    { DOUBLE_SEMI }

    (* single-char operators/punctuation *)
    | ';'     { SEMI }
    | ':'     { COLON }
    | '='     { EQ }
    | '|'     { BAR }
    | '+'     { PLUS }
    | '<'     { LT }
    | '>'     { GT }
    | '('     { LPAREN }
    | ')'     { RPAREN }
    | '{'     { LBRACE }
    | '}'     { RBRACE }
    | ','     { COMMA }
    | '.'     { DOT }

    (* literals and identifiers *)
    | '"'           { STRING (read_string (Buffer.create 16) lexbuf) }
    | float as s    { FLOAT (float_of_string s) }
    | int as s      { INT (int_of_string s) }
    | "_"           { UNDERSCORE }
    | lident as s   { LIDENT s }
    | uident as s   { UIDENT s }
    | eof           { EOF }
    | _ as c        { raise (Lex_error (Printf.sprintf "Unexpected '%c'" c)) }

and read_string buf = parse
    | '"'       { Buffer.contents buf }
    | '\\' 'n'  { Buffer.add_char buf '\n'; read_string buf lexbuf }
    | '\\' 't'  { Buffer.add_char buf '\t'; read_string buf lexbuf } 
    | '\\' '"'  { Buffer.add_char buf '"'; read_string buf lexbuf } 
    | '\\' '\\' { Buffer.add_char buf '\\'; read_string buf lexbuf }
    | '\n'      { Lexing.new_line lexbuf; Buffer.add_char buf '\n'; read_string buf lexbuf }
    | eof       { raise (Lex_error "Unterminated string literal") }
    | _ as c    { Buffer.add_char buf c; read_string buf lexbuf }
