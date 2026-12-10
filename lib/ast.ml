type typ =
  | Bool
  | Int
  | TVar of string
  | Arrow of typ * typ
  | Record of (string * typ) list
;;

type expr =
  | IntLit
  | BoolLit
  | RecordLit of (string * expr) list
  | Var of string
  | Add of expr * expr
  | Let of string * expr * expr
  | LetRec of string * expr * typ * expr
  | If of expr * expr * expr
  | App of expr * expr
  | Fun of string * typ * expr
  | Field of expr * string
;;

type type_error =
  | Unbound_var of string
  | Type_mismatch of { expected: typ; actual: typ }
  | Not_a_function of typ
  | Missing_field of string
  | Duplicate_field of string
  | Not_a_record of typ
  | Invalid_record of string
  | Infinite_type of string * typ
;;

let rec string_of_typ = function
  | Bool -> "Bool"
  | Int -> "Int"
  | TVar v -> v
  | Arrow (param, ret) -> 
    (match param with
    | Arrow _ -> Printf.sprintf "(%s) -> %s" (string_of_typ param) (string_of_typ ret)
    | _ -> Printf.sprintf "%s -> %s" (string_of_typ param) (string_of_typ ret))
  | Record lst -> 
      List.map (fun (name, typ) -> name ^ ": " ^ (string_of_typ typ)) lst
      |> String.concat ", "
      |> Printf.sprintf "{ %s }"
;;

let string_of_error = function
  | Unbound_var name -> Printf.sprintf "Unbound variable '%s'" name
  | Type_mismatch { expected; actual } -> 
    Printf.sprintf "Type mismatch! Expected: %s, got: %s" 
      (string_of_typ expected) (string_of_typ actual)
  | Not_a_function t -> Printf.sprintf "Expected a function, found: %s" (string_of_typ t)
  | Missing_field f -> Printf.sprintf "Field '%s' doesn't exist" f
  | Duplicate_field f -> Printf.sprintf "Duplicate fields '%s'" f
  | Not_a_record found -> 
    Printf.sprintf "Cannot access fields of a non-record type '%s'" @@ string_of_typ found
  | Invalid_record e -> Printf.sprintf "Invalid record %s" e
  | Infinite_type (name, typ) -> 
    Printf.sprintf "Self-referential type '%s' found for '%s'" name (string_of_typ typ)
;;
