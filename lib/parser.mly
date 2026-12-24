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

  let curry_fun params body =
    match params with
    | [] -> Fun ("_", Some Unit, body)
    | _ -> List.fold_right (fun (name, annot) acc -> Fun (name, annot, acc)) params body

  let curry_app fn_e args =
    List.fold_left (fun acc arg -> App (acc, arg)) fn_e args
%}

%token <int> INT
%token <float> FLOAT
%token <bool> BOOL
%token <string> STRING LIDENT UIDENT

%token FN LET IF THEN ELSE TYPE MATCH WITH
%token DOUBLE_SEMI SEMI COLON EQ PLUS ARROW FAT_ARROW BAR
%token LT GT
%token LPAREN RPAREN LBRACE RBRACE COMMA DOT EOF UNDERSCORE

%right ARROW
%left PLUS
(* %nonassoc LT GT *)

%start <Ast.program> program
%%

program:
    | decls = list(decl); EOF { decls }

decl:
    | TYPE; name = UIDENT; params = type_params; EQ; 
      option(BAR); variants = separated_nonempty_list(BAR, variant); option(DOUBLE_SEMI)
        { TypeDecl { name; params; variants } }
    | FN; name = LIDENT; type_params = type_params; params = fn_params; ARROW; 
      ret_ty = typ; EQ; body = body; option(DOUBLE_SEMI)
        { FnDecl { name; type_params; params; ret_ty; body } }

fn_params:
    | groups = nonempty_list(fn_param_group) { List.concat groups }

fn_param_group:
    | LPAREN; RPAREN
        { ["_", Unit] }
    | LPAREN; ps = separated_nonempty_list(COMMA, typed_param); RPAREN  
        { ps }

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
    | name = LIDENT; annot = option(preceded(COLON, typ))
        { (name, annot) }

lambda_params:
    | groups = nonempty_list(lambda_param_group) { List.concat groups }

lambda_param_group:
    | LPAREN; RPAREN 
        { ["_", Some Unit] }
    | LPAREN; ps = separated_nonempty_list(COMMA, lambda_param); RPAREN 
        { ps }

typ:
    | name = UIDENT
        { primitive_or_ctor name [] }
    | name = UIDENT; LT; args = separated_nonempty_list(COMMA, typ); GT
        { primitive_or_ctor name args }
    | v = LIDENT
        { TVar v }
    | t1 = typ; ARROW; t2 = typ
        { Arrow (t1, t2) }
    | LPAREN; RPAREN
        { Unit }
    | LPAREN; t1 = typ; COMMA; rest = separated_nonempty_list(COMMA, typ); RPAREN
        { Tuple (t1 :: rest) }
    | LBRACE; fields = separated_nonempty_list(COMMA, typed_param); RBRACE
        { Record fields }
    | LPAREN; t = typ; RPAREN
        { t }

body:
    | LET; name = LIDENT; annot = option(preceded(COLON, typ)); EQ; value = expr; SEMI; body = body 
        { Let (name, annot, value, body) }
    | e = expr 
        { e }

expr:
    | MATCH; scrut = expr; WITH; option(BAR); arms = separated_nonempty_list(BAR, arm)
        { Match (scrut, arms) }
    | e = arm_expr
        { e }

arm_expr:
    | IF; c = expr; THEN; t = arm_expr; ELSE; f = arm_expr 
        { If (c, t, f) }
    | FN; params = lambda_params; FAT_ARROW; b = arm_expr  
        { curry_fun params b }
    | e = bin_expr
        { e }

arm:
    | pat = pattern; FAT_ARROW; rhs = arm_expr { (pat, rhs) }

pattern:
    | UNDERSCORE        { PWild }
    | LPAREN; RPAREN    { PUnit }
    | n = INT           { PInt n }
    | b = BOOL          { PBool b }
    | s = STRING        { PString s }
    | v = LIDENT        { PVar v }
    | c = UIDENT        { PCtor (c, []) }
    | LPAREN; p = pattern; RPAREN { p }
    | LPAREN; p1 = pattern; COMMA; rest = separated_nonempty_list(COMMA, pattern); RPAREN
        { PTuple (p1 :: rest) }
    | c = UIDENT; LPAREN; args = separated_nonempty_list(COMMA, pattern); RPAREN
        { PCtor (c, args) }

bin_expr:
    | e1 = bin_expr; PLUS; e2 = bin_expr { Add (e1, e2) }
    | e = unary_expr                     { e }

unary_expr:
    | e = app_expr { e }

app_expr:
    | f = app_expr; LPAREN; RPAREN
        { App (f, UnitLit) }
    | f = app_expr; LPAREN; arg = expr; RPAREN
        { App (f, arg) }
    | f = app_expr; LPAREN; e1 = expr; COMMA; rest = separated_nonempty_list(COMMA, expr); RPAREN
        { curry_app f (e1::rest) }
    | e = postfix_expr
        { e }

postfix_expr:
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
    | c = UIDENT                { Ctor c }
    | LPAREN; e = expr; RPAREN  { e }
    | LPAREN; e1 = expr; COMMA; rest = separated_nonempty_list(COMMA, expr); RPAREN
        { TupleLit (e1 :: rest) }
    | LBRACE; fields = separated_nonempty_list(COMMA, record_field); RBRACE  
        { RecordLit fields }
    | LBRACE; b = body; RBRACE
        { b }

record_field:
    | name = LIDENT; COLON; value = expr { (name, value) }
