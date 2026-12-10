open Ast
open Typecheck

let rec occurs (name: string) (typ: typ) = 
  match typ with
  | TVar t when t = name -> true
  | Arrow (pt, rt) -> (occurs name pt) || (occurs name rt)
  | Record flds -> List.exists (fun (_, ty) -> occurs name ty) flds
  | _ -> false

and apply_subst (subs: (string * typ) list) (typ: typ) =
  let sub t_name sxs = 
    (match List.find_map (fun (s_name, s_type) -> if s_name = t_name then Some s_type else None) sxs with
    | Some x -> x
    | None -> TVar t_name)
  in
  match typ with
  | TVar t -> sub t subs
  | Arrow (p, r) ->
      Arrow (apply_subst subs p, apply_subst subs r)
  | Record lst -> Record (List.map (fun (fn, fty) -> (fn, apply_subst subs fty)) lst)
  | t -> t

and unify (ty1: typ) (ty2: typ) =
  let open Result.Syntax in
  let rec aux t1 t2 =
    match (t1, t2) with
    | (TVar a, TVar b) when a = b -> Ok []
    | (TVar a, t) | (t, TVar a)->
      (match occurs a t with
      | true -> Error (Infinite_type (a, t))
      | false -> Ok [(a, t)])
    | (Arrow (p1, r1), Arrow (p2, r2)) ->
      let* s1 = aux p1 p2 in
      let+ s2 = aux (apply_subst s1 r1) (apply_subst s1 r2) in
      (List.map (fun (nm, typ) -> (nm, apply_subst s2 typ)) s1) @ s2
    | (Record lst1, Record lst2) ->
      let+ uni = result_map2 (fun (_, tx) (_, ty) -> aux tx ty) lst1 lst2 in
      List.map2 (fun (name, typ) subs -> (name, apply_subst subs typ)) lst2 uni
    | (Int, Int) | (Bool, Bool) -> Ok []
    | (x, y) -> Error (Type_mismatch { expected = x; actual = y })
  in 
  let+ unid = aux ty1 ty2 in
  unid
;;
