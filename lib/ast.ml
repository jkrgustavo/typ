type typ =
  | TError
  | Unit | Bool | Int | Float | String
  | TVar of string
  | TApp of string * typ list
  | TRigid of string
  | Arrow of typ * typ 
  | Record of (string * typ) list
  | Tuple of typ list
[@@deriving show { with_path = false }]

type pattern =
  | PUnit | PInt of int | PBool of bool | PString of string (* TODO: | PFloat *)
  | PWild
  | PVar of string
  | PCtor of string * pattern list
  | PTuple of pattern list
[@@deriving show { with_path = false }]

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

type type_error =
  | Unbound_var of string
  | Type_mismatch of { expected: typ; actual: typ }
  | Not_a_function of typ
  | Missing_field of string
  | Duplicate_fields of string list
  | Not_a_record of typ
  | Invalid_record of string
  | Infinite_type of string * typ
  | Arity_mismatch of { expected: int; actual: int }
  | Unknown_ctor of string
  | Unknown_type of typ
  | Undeclared_type_var of typ
[@@deriving show { with_path = false }]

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

let string_of_error = function
  | Unbound_var name -> Printf.sprintf "[Unbound variable] '%s'" name
  | Type_mismatch { expected; actual } -> 
      Printf.sprintf "[Type mismatch] Expected: '%s', got: '%s'" 
        (string_of_typ expected) 
        (string_of_typ actual)
  | Not_a_function t -> 
      Printf.sprintf 
        "[Not a function] Expected a function, found type '%s'" 
        (string_of_typ t)
  | Missing_field f -> Printf.sprintf "[Missing field] Field '%s' doesn't exist" f
  | Duplicate_fields f -> 
      List.map (fun name -> Printf.sprintf "{ %s }" name) f 
      |> String.concat ", " 
      |> Printf.sprintf "[Duplicate fields] '%s'"
  | Not_a_record found -> 
      Printf.sprintf 
        "[Not a record] Cannot access fields of a non-record type '%s'" 
        (string_of_typ found)
  | Invalid_record e -> Printf.sprintf "[Invalid record] '%s'" e
  | Infinite_type (name, typ) -> 
      Printf.sprintf 
        "[Infinite type] Self-referential type '%s' found for '%s'" 
        name 
        (string_of_typ typ)
  | Arity_mismatch { expected; actual } ->
      Printf.sprintf "[Arity_mismatch] Expected %d args, got %d args" expected actual
  | Unknown_ctor c ->
      Printf.sprintf "[Unknown constructor] Unknown constructor: '%s'" c
  | Unknown_type t ->
      Printf.sprintf "[Unknown type] Unknown type: '%s'" (string_of_typ t)
  | Undeclared_type_var t -> 
      Printf.sprintf "[Undeclared type var] Undeclared type var '%s'" @@ string_of_typ t
;;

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
