open Typ.Ast
open Typ.Unify
open Typ.Typecheck

let is_infinite = function Infinite_type _ -> true | _ -> false
let is_mismatch = function Type_mismatch _ -> true | _ -> false

let uni_pass = [
  (Arrow (TVar "?a", TVar "?b"), Arrow (Arrow (Int, TVar "?b"), Bool), Arrow (Arrow (Int, Bool), Bool));
  (Arrow (Arrow (Int, TVar "?b"), Bool), Arrow (TVar "?a", TVar "?b"), Arrow (Arrow (Int, Bool), Bool));
  (Arrow (TVar "?a", TVar "?a"), Arrow (TVar "?b", TVar "?b"), Arrow (TVar "?b", TVar "?b"));
  (Record [("x", TVar "?a"); ("y", TVar "?a")], Record [("y", Int); ("x", TVar "?b")], Record [("x", Int); ("y", Int)]);
]

let uni_fail = [
  (* Infinite type (occurs check) *)
  (Arrow (TVar "?a", TVar "?b"), Arrow (TVar "?b", Arrow (TVar "?a", Int)), is_infinite);
  (* Conflicting constraints on ?a *)
  (Arrow (TVar "?a", TVar "?a"), Arrow (Int, Bool), is_mismatch);
  (* Conflicting constraints on ?a across record fields *)
  (Record [("x", TVar "?a"); ("y", TVar "?a")], Record [("x", Int); ("y", Bool)], is_mismatch);
  (* Mismatched record field names *)
  (Record [("x", Int)], Record [("y", Int)], is_mismatch);
  (* Mismatched record field count *)
  (Record [("x", Int); ("y", Bool)], Record [("x", Int)], is_mismatch);
]

let () =
  List.iter
    (fun (a, b, expected) ->
      match unify a b with
      | Ok subst ->
        let a' = apply_subst subst a in
        let b' = apply_subst subst b in
        if not (typ_equal a' b') then
          failwith
            (Printf.sprintf "Unify invariant broken: %s <> %s"
               (string_of_typ a') (string_of_typ b'));
        if not (typ_equal a' expected) then
          failwith
            (Printf.sprintf "Unify mismatch: expected %s, got %s"
               (string_of_typ expected) (string_of_typ a'))
      | Error e ->
        failwith
          (Printf.sprintf "Expected Ok for (%s, %s), got Error: %s"
             (string_of_typ a) (string_of_typ b) (string_of_error e)))
    uni_pass;

  List.iter
    (fun (a, b, check_err) ->
      match unify a b with
      | Ok subst ->
        failwith
          (Printf.sprintf "Expected Error for (%s, %s), but unified to %s"
             (string_of_typ a) (string_of_typ b)
             (string_of_typ (apply_subst subst a)))
      | Error e ->
        if not (check_err e) then
          failwith
            (Printf.sprintf "Unexpected error kind for (%s, %s): %s"
               (string_of_typ a) (string_of_typ b) (string_of_error e)))
    uni_fail;

  print_endline "All unify tests passed!"
