open Ast
open Utils

type subst = (string * typ) list

let rec occurs (name: string) = function 
  | TVar t -> t = name
  | TApp (_, args) -> List.exists (occurs name) args
  | TRigid _ -> false
  | Arrow (param, return) -> occurs name param || occurs name return
  | Record flds -> List.exists (fun (_, ty) -> occurs name ty) flds
  | Tuple lst -> List.exists (fun ty -> occurs name ty) lst
  | Unit | Bool | Int | Float | String | TError -> false
;;

let rec apply_subst (subs: (string * typ) list) = function
  | TVar t ->
      (match List.assoc_opt t subs with
      | Some x -> x
      | None -> TVar t)
  | TApp (name, args) -> TApp (name, List.map (apply_subst subs) args)
  | Arrow (param, return) ->
      Arrow (apply_subst subs param, apply_subst subs return)
  | Record lst -> Record (List.map (fun (fn, fty) -> (fn, apply_subst subs fty)) lst)
  | Tuple vals -> Tuple (List.map (fun v -> apply_subst subs v) vals)
  | (TError | Unit | Float | Int | Bool | String | TRigid _) as t -> t

and compose (s1: subst) (s2: subst) : subst =
  List.map (fun (name, ty) -> (name, apply_subst s2 ty)) s1 @ s2
;;

let rec unify (ty1: typ) (ty2: typ) : subst =
  let mismatch () = Diag.error (Type_mismatch { expected = ty1; actual = ty2 }); [] in
  match ty1, ty2 with
  | TVar a, TVar b when a = b -> []
  | TRigid a, TRigid b when a = b -> []
  | TVar a, t | t, TVar a ->
      (match occurs a t with
      | true -> Diag.error (Infinite_type (a, t)); [(a, TError)]
      | false -> [(a, t)])
  | TApp (n1, args1), TApp (n2, args2) when n1 = n2 ->
      if List.length args1 <> List.length args2 then mismatch ()
      else unify_list args1 args2
  | Tuple vs1, Tuple vs2 ->
      if List.length vs1 <> List.length vs2 then mismatch ()
      else unify_list vs1 vs2
  | Arrow (p1, r1), Arrow (p2, r2) ->
      unify_list [p1; r1] [p2; r2]
  | Record lst1, Record lst2 ->
      unify_records ~mismatch:(fun () -> ignore (mismatch ())) lst1 lst2
  | Bool, Bool | Int, Int | Float, Float | String, String | Unit, Unit -> []
  | TError, _ | _, TError -> []
  | _ -> mismatch ()

and unify_list (ts1: typ list) (ts2: typ list): subst =
  List.fold_left2
    (fun acc t1 t2 ->
      let s = unify (apply_subst acc t1) (apply_subst acc t2) in
      compose acc s)
    [] ts1 ts2

and unify_records ~mismatch (l1: (string * typ) list) (l2: (string * typ) list): subst =
  let rec merge acc shape_err xs ys =
    match xs, ys with
    | [], [] -> if shape_err then mismatch (); acc
    | (k1, t1) :: r1, (k2, t2) :: r2 ->
        let cmp = String.compare k1 k2 in
        if cmp = 0 then
          let s = unify (apply_subst acc t1) (apply_subst acc t2) in
          merge (compose acc s) shape_err r1 r2
        else if cmp < 0 then
          merge acc true r1 ys
        else
          merge acc true xs r2
    | _ :: _, [] | [], _ :: _ ->
        mismatch ();
        acc
  in
  merge [] false (sort_fields l1) (sort_fields l2)
;;
