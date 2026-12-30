open Effect.Deep
open Ast


type type_error =
  | Unbound_var of string
  | Type_mismatch of { expected: typ; actual: typ }
  | Not_a_function of typ
  | Missing_field of string
  | Duplicate_fields of string list
  | Duplicate_definition of string
  | Not_a_record of typ
  | Invalid_record of string
  | Infinite_type of string * typ
  | Arity_mismatch of { expected: int; actual: int }
  | Unknown_ctor of string
  | Unknown_type of typ
  | Undeclared_type_var of typ
  | Non_exhaustive_match of { scrutinee: typ; missing: pattern list }
  | Redundant_pattern of { scrutinee: typ; redundant: pattern list }
[@@deriving show { with_path = false }]

type item = {
  context: string list;
  error: type_error;
}

type _ Effect.t += 
  | Emit : item -> unit Effect.t
  | Count : int Effect.t

exception Max_errors_reached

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
  | Non_exhaustive_match { scrutinee; missing } ->
      Printf.sprintf "[Non-exhaustive match] Missing patterns for type '%s': %s" 
        (string_of_typ scrutinee)
        (List.map string_of_pattern missing |> String.concat "| ")
  | Redundant_pattern { scrutinee; redundant } ->
      Printf.sprintf "[Redundant pattern] These patterns for type '%s' are redundant: %s"
        (string_of_typ scrutinee)
        (List.map string_of_pattern redundant |> String.concat "| ")
  | Duplicate_definition name -> 
      Printf.sprintf "[Duplicate definition] A definition for '%s' is already defined"
      name
;;


let string_of_item item =
  let context = 
    item.context
    |> List.map (Printf.sprintf "in %s:") 
    |> String.concat "\n"
  in
  let err = string_of_error item.error in
  context ^ "\n\t" ^ err
;;

let error (err : type_error): unit = 
  Effect.perform (Emit { context = []; error = err })

let error_count () =
  Effect.perform Count

let with_context (label: string) (f: unit -> 'a): 'a =
  match f () with
  | x -> x
  | effect (Emit item), k ->
      let enriched = { item with context = label :: item.context } in
      (match Effect.perform (Emit enriched) with
      | () -> continue k ()
      | exception exn -> discontinue k exn)
;;

let observe (f: unit -> 'a): 'a * bool =
  let before = error_count () in
  let x = f () in
  (x, error_count () > before)

let collect ?(max_errors = 20) (f: unit -> 'a): 'a option * item list =
  let rev_errors = ref [] in
  let count = ref 0 in
  match f () with
  | res -> (Some res, List.rev !rev_errors)
  | exception Max_errors_reached -> (None, List.rev !rev_errors)
  | effect (Count), k -> continue k !count
  | effect (Emit item), k ->
    rev_errors := item :: !rev_errors;
    incr count;
    if !count >= max_errors then
      discontinue k Max_errors_reached
    else
      continue k ()
;;
