open Effect.Deep

type item = {
  context: string list;
  error: Ast.type_error;
}

let string_of_item item =
  let context = 
    item.context
    |> List.map (Printf.sprintf "in %s:") 
    |> String.concat "\n"
  in
  let err = Ast.string_of_error item.error in
  context ^ "\n\t" ^ err
;;

type _ Effect.t += Emit : item -> unit Effect.t

exception Max_errors_reached

let error (err : Ast.type_error): unit = 
  Effect.perform (Emit { context = []; error = err })

let with_context (label: string) (f: unit -> 'a): 'a =
  match f () with
  | x -> x
  | effect (Emit item), k ->
      let enriched = { item with context = label :: item.context } in
      (match Effect.perform (Emit enriched) with
      | () -> continue k ()
      | exception exn -> discontinue k exn)
;;

let collect ?(max_errors = 20) (f: unit -> 'a): 'a option * item list =
  let rev_errors = ref [] in
  let count = ref 0 in
  match f () with
  | res -> (Some res, List.rev !rev_errors)
  | exception Max_errors_reached -> (None, List.rev !rev_errors)
  | effect (Emit item), k ->
    rev_errors := item :: !rev_errors;
    incr count;
    if !count >= max_errors then
      discontinue k Max_errors_reached
    else
      continue k ()
;;
