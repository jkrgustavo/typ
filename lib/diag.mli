
type type_error =
  | Unbound_var of string
  | Type_mismatch of { expected: Ast.typ; actual: Ast.typ }
  | Not_a_function of Ast.typ
  | Missing_field of string
  | Duplicate_fields of string list
  | Duplicate_definition of string
  | Not_a_record of Ast.typ
  | Invalid_record of string
  | Infinite_type of string * Ast.typ
  | Arity_mismatch of { expected: int; actual: int }
  | Unknown_ctor of string
  | Unknown_type of Ast.typ
  | Undeclared_type_var of Ast.typ
  | Non_exhaustive_match of { scrutinee: Ast.typ; missing: Ast.pattern list }
  | Redundant_pattern of { scrutinee: Ast.typ; redundant: Ast.pattern list }
[@@deriving show { with_path = false }]

type item = {
  context: string list;
  error: type_error;
}

val string_of_error: type_error -> string
val string_of_item: item -> string

val error: type_error -> unit

val with_context: string -> (unit -> 'a) -> 'a

val observe: (unit -> 'a) -> 'a * bool

val collect: ?max_errors:int -> (unit -> 'a) -> 'a option * item list
