%{
  open Ast

  let primitive_or_ctor name args = 
    match (name, args) with
    | ("Unit", [])   -> Unit
    | ("Bool", [])   -> Bool
    | ("Int", [])    -> Int
    | ("Float", [])  -> Float
    | ("String", []) -> String
    | _              -> TApp (name, args)
%}

%token <int> INT
%token <float> FLOAT
%token <bool> BOOL
%token <string> STRING LIDENT UIDENT

%token FN LET IF THEN ELSE TYPE
%token DOUBLE_SEMI SEMI COLON EQ PLUS ARROW FAT_ARROW BAR
%token LT GT
%token LPAREN RPAREN LBRACE RBRACE COMMA DOT EOF

(* %right ARROW *)
%left PLUS
(* %nonassoc LT GT *)

%start <Ast.program> program
%%

program:
    | decls = list(decl); EOF { decls }

decl:
    | TYPE; name = UIDENT; params = type_params; EQ; 
      option(BAR); variants = separated_nonempty_list(BAR, variant); DOUBLE_SEMI
      { TypeDecl { name; params; variants } }
    | FN; name = LIDENT; type_params = type_params; LPAREN; params = separated_list(COMMA, typed_param); 
      RPAREN; ARROW; ret_ty = typ; EQ; body = body; DOUBLE_SEMI
      { FnDecl { name; type_params; params; ret_ty; body } }

type_params:
    | (* empty *)                                         { [] }
    | LT; ps = separated_nonempty_list(COMMA, LIDENT); GT { ps }

variant:
    | name = UIDENT 
        { (name, []) }
    | name = UIDENT; LPAREN; args = separated_nonempty_list(COMMA, typ); RPAREN 
        { (name, args) }

typed_param:
    | name = LIDENT; COLON; ty = typ { (name, ty) }

lambda_param:
    | name = LIDENT; annot = option(preceded(COLON, typ)) { (name, annot) }

typ:
    | name = UIDENT             
        { primitive_or_ctor name [] }
    | name = UIDENT; LT; args = separated_nonempty_list(COMMA, typ); GT
        { primitive_or_ctor name args }
    | v = LIDENT
        { TVar v }
    | FN; LPAREN; params = separated_list(COMMA, typ); RPAREN; ARROW; return = typ
        { Arrow (params, return) }
    | LBRACE; fields = separated_nonempty_list(COMMA, typed_param); RBRACE
        { Record fields }
    | LPAREN; t = typ; RPAREN   
        { t }

body:
    | LET; name = LIDENT; _annot = option(preceded(COLON, typ)); EQ; value = expr; SEMI; body = body 
        { Let (name, value, body) }
    | e = expr 
        { e }

expr:
    | IF; c = expr; THEN; t = expr; ELSE; f = expr 
        { If (c, t, f) }
    | FN; LPAREN; params = separated_list(COMMA, lambda_param); RPAREN; FAT_ARROW; b = expr  
        { Fun (params, b) }
    | e = bin_expr
        { e }

bin_expr:
    | e1 = bin_expr; PLUS; e2 = bin_expr { Add (e1, e2) }
    | e = unary_expr                     { e }

unary_expr:
    | e = postfix_expr { e }

postfix_expr:
    | f = postfix_expr; LPAREN; args = separated_list(COMMA, expr); RPAREN  
        { match f with
          | Ctor (name, []) -> Ctor (name, args)
          | _ -> App (f, args) }
    | r = postfix_expr; DOT; field = LIDENT
        { Field (r, field) }
    | e = atom
        { e }

atom:
    | LPAREN; RPAREN            { UnitLit }
    | n = INT                   { IntLit n }
    | f = FLOAT                 { FloatLit f }
    | b = BOOL                  { BoolLit b }
    | s = STRING                { StringLit s }
    | x = LIDENT                { Var x }
    | c = UIDENT                { Ctor (c, []) }
    | LPAREN; e = expr; RPAREN  { e }
    | LBRACE; fields = separated_nonempty_list(COMMA, record_field); RBRACE  
        { RecordLit fields }
    | LBRACE; b = body; RBRACE
        { b }

record_field:
    | name = LIDENT; COLON; value = expr { (name, value) }
