type typ =
  | TError
  | Unit | Bool | Int | Float | String
  | TVar of string
  | TApp of string * typ list
  | TRigid of string
  | Arrow of typ * typ 
  | Record of (string * typ) list
  | Tuple of typ list
[@@deriving eq, show { with_path = false }]

type pattern =
  | PUnit | PInt of int | PBool of bool | PString of string (* TODO: | PFloat *)
  | PWild
  | PVar of string
  | PCtor of string * pattern list
  | PTuple of pattern list
[@@deriving eq, show { with_path = false }]

type expr =
  | UnitLit
  | IntLit of int
  | FloatLit of float
  | BoolLit of bool
  | StringLit of string
  | RecordLit of (string * expr) list
  | TupleLit of expr list
  | Var of string
  | Ctor of string
  | Add of expr * expr
  | Let of string * typ option * expr * expr
  | LetRec of string * typ * expr * expr
  | If of expr * expr * expr
  | Match of expr * (pattern * expr) list
  | App of expr * expr
  | Fun of string * typ option * expr
  | Field of expr * string
[@@deriving show { with_path = false }]

type decl =
  | TypeDecl of { 
      name: string; 
      params: string list; 
      variants: (string * typ list) list 
    }
  | FnDecl of { 
      name: string; 
      type_params: string list; 
      params: (string * typ) list; 
      ret_ty: typ; 
      body: expr; 
    }
[@@deriving show { with_path = false }]

type program = decl list

let rec string_of_typ = function
  | TVar v | TRigid v -> v
  | TApp (name, []) -> name
  | TApp (name, args) ->
    Printf.sprintf "%s<%s>" name (String.concat ", " (List.map string_of_typ args))
  | Arrow (param, return) -> 
      let p_str = match param with
        | Arrow _ -> Printf.sprintf "(%s)" (string_of_typ param)
        | _ -> string_of_typ param
      in
      Printf.sprintf "%s -> %s" p_str (string_of_typ return)
  | Record lst -> 
      List.map (fun (name, typ) -> name ^ ": " ^ (string_of_typ typ)) lst
      |> String.concat ", "
      |> Printf.sprintf "{ %s }"
  | Tuple lst ->
      List.map string_of_typ lst
      |> String.concat ", "
      |> Printf.sprintf "(%s)"
  | t -> show_typ t
;;

let rec string_of_pattern = function
  | PUnit -> "()"
  | PWild -> "_"
  | PInt i -> string_of_int i
  | PBool b -> string_of_bool b
  | PString s -> s
  | PVar v -> v
  | PTuple vals-> Printf.sprintf "(%s)" (List.map string_of_pattern vals |> String.concat ", ")
  | PCtor (name, args) when List.length args = 0 -> Printf.sprintf "%s" name
  | PCtor (name, args)-> 
      Printf.sprintf "%s(%s)" 
        name (List.map string_of_pattern args |> String.concat ", ")

let expr_label = function
  | Let (name, _, _, _) -> "let " ^ name
  | Var x -> "var " ^ x
  | Ctor c -> "ctor " ^ c
  | App _ -> "app"
  | Add _ -> "add"
  | If _ -> "if"
  | Match _ -> "match"
  | Fun (p, _, _) -> "fn " ^ p
  | Field (_, f) -> "." ^ f
  | RecordLit _ -> "record"
  | TupleLit _ -> "tuple"
  | e -> show_expr e
