type typ =
  | Unit | Bool | Int | Float | String
  | TVar of string
  | TApp of string * typ list
  | TRigid of string
  | Arrow of typ list * typ 
  | Record of (string * typ) list
[@@deriving show { with_path = false }]

type expr =
  | UnitLit
  | IntLit of int
  | FloatLit of float
  | BoolLit of bool
  | StringLit of string
  | RecordLit of (string * expr) list
  | Var of string
  | Ctor of string * expr list
  | Add of expr * expr
  | Let of string * expr * expr
  | LetRec of string * expr * typ * expr
  | If of expr * expr * expr
  | App of expr * expr list
  | Fun of (string * typ option) list * expr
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
[@@deriving show { with_path = false }]

let rec string_of_typ = function
  | TVar v | TRigid v -> v
  | TApp (name, []) -> name
  | TApp (name, args) ->
    Printf.sprintf "%s<%s>" name (String.concat ", " (List.map string_of_typ args))
  | Arrow (params, return) -> 
      params
      |> List.map (fun p -> string_of_typ p)
      |> String.concat ", "
      |> (fun s -> Printf.sprintf "(%s) -> %s" s (string_of_typ return))
  | Record lst -> 
      List.map (fun (name, typ) -> name ^ ": " ^ (string_of_typ typ)) lst
      |> String.concat ", "
      |> Printf.sprintf "{ %s }"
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
;;
