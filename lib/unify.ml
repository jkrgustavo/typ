open Ast
open Utils

type subst = (string * typ) list

let rec occurs (name: string) = function 
  | TVar t -> t = name
  | TApp (_, args) -> List.exists (occurs name) args
  | TRigid _ -> false
  | Arrow (params, return) -> (List.exists (occurs name) params) || (occurs name return)
  | Record flds -> List.exists (fun (_, ty) -> occurs name ty) flds
  | Unit | Bool | Int | Float | String -> false
;;

let rec apply_subst (subs: (string * typ) list) = function
  | TVar t ->
      (match List.assoc_opt t subs with
      | Some x -> x
      | None -> TVar t)
  | TApp (name, args) -> TApp (name, List.map (apply_subst subs) args)
  | Arrow (params, return) ->
      Arrow (List.map (apply_subst subs) params, apply_subst subs return)
  | Record lst -> Record (List.map (fun (fn, fty) -> (fn, apply_subst subs fty)) lst)
  | t -> t

and compose (s1: subst) (s2: subst) : subst =
  List.map (fun (name, ty) -> (name, apply_subst s2 ty)) s1 @ s2
;;

let rec unify (ty1: typ) (ty2: typ) : (subst, type_error) result =
  let mismatch = Type_mismatch { expected = ty1; actual = ty2 } in
  match ty1, ty2 with
  | TVar a, TVar b when a = b -> Ok []
  | TVar a, t | t, TVar a ->
      if occurs a t then Error (Infinite_type (a, t))
      else Ok [(a, t)]
  | TRigid a, TRigid b when a = b -> Ok []
  | TApp (n1, args1), TApp (n2, args2) when n1 = n2 ->
      unify_list ~on_mismatch:mismatch args1 args2
  | Arrow (p1, r1), Arrow (p2, r2) ->
      unify_list ~on_mismatch:mismatch (p1 @ [r1]) (p2 @ [r2])
  | Record lst1, Record lst2 ->
      let l1 = sort_fields lst1 and l2 = sort_fields lst2 in
      if not (List.equal String.equal (List.map fst l1) (List.map fst l2)) then Error (mismatch)
      else unify_list ~on_mismatch:mismatch (List.map snd l1) (List.map snd l2) 
  | Bool, Bool | Int, Int | Float, Float | String, String | Unit, Unit -> Ok []
  | (expected, actual) -> Error (Type_mismatch { expected; actual })

and unify_list ~on_mismatch (ts1: typ list) (ts2: typ list) : (subst, type_error) result =
  let open Result.Syntax in
  let rec aux acc l1 l2 =
    match l1, l2 with
    | [], [] -> Ok acc
    | t1::r1, t2::r2 ->
        let* s = unify (apply_subst acc t1) (apply_subst acc t2) in
        aux (compose acc s) r1 r2
    | _ -> Error on_mismatch
  in
  aux [] ts1 ts2
;;
