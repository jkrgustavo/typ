(* [@@@warning "-26-27-32-37"] *)

(* 

  T1 <: T2 means T1 can be used anywhere T2 can 

  Point2D { x: Int, y: Int } <: HasX { x: Int }

*)

open Ast

module Env = Map.Make (String)

let field_duplicates lst =
  let seen = Hashtbl.create (List.length lst) in
  let dups = Hashtbl.create 16 in
  List.iter
    (fun (name, _) ->
      if Hashtbl.mem seen name then Hashtbl.replace dups name ()
      else Hashtbl.replace seen name ())
    lst;
  Hashtbl.to_seq_keys dups |> List.of_seq
;;

let result_map f lst =
  let rec aux acc = function
    | [] -> Ok (List.rev acc)
    | (name, expr) :: xs ->
      (match f expr with
      | Ok t -> aux ((name, t) :: acc) xs
      | Error e -> Error e)
  in
  aux [] lst
;;

let result_map2 f lst1 lst2 =
  let rec aux acc l1 l2 = 
    match l1, l2 with
    | [], [] -> Ok (List.rev acc)
    | (n1, x1)::x1s, (n2, x2)::x2s -> 
        (match (f (n1, x1) (n2, x2)) with
        | Ok t -> aux (t::acc) x1s x2s
        | Error e -> Error e)
    | _ -> Ok (List.rev acc) 
  in
  aux [] lst1 lst2
;;

let rec typecheck (env: typ Env.t) : expr -> (typ, type_error) result = 
  let open Result.Syntax in
  function
  | Var name -> Env.find_opt name env |> Option.to_result ~none:(Unbound_var name)
  | IntLit -> Ok Int
  | BoolLit -> Ok Bool
  | Add (e1, e2) -> 
    let* () = expct env e1 Int in
    let* () = expct env e2 Int in
    Ok Int
  | Let (name, e1, e2) ->
    let* t1 = typecheck env e1 in
    typecheck (Env.add name t1 env) e2
  | LetRec (name, e1, t1, e2) -> 
    let env1 = Env.add name t1 env in
    let* () = expct env1 e1 t1 in
    typecheck (Env.add name t1 env) e2
  | If (cond, then_e, else_e) ->
    let* () = expct env cond Bool in
    let* t1 = typecheck env then_e in
    let+ () = expct env else_e t1 in
    t1
  | Fun (name, param_typ, body) -> 
    let+ body_typ = typecheck (Env.add name param_typ env) body in
    Arrow (param_typ, body_typ)
  | App (fn_e, arg_e) ->
    let* fn_t = typecheck env fn_e in
    (match fn_t with
    | Arrow (param_t, body_t) -> 
      let+ () = expct env arg_e param_t in
      body_t
    | other -> Error (Not_a_function other))
  | RecordLit lst -> 
    let dups = field_duplicates lst in
    (match dups with
    | [] -> 
      let* record = result_map (typecheck env) lst in
      let record = List.sort (fun (n1, _) (n2, _) -> Stdlib.compare n1 n2) record in
      Ok (Record record)
    | ds -> 
      let msg = 
        List.map (fun name -> Printf.sprintf "{ %s }" name) ds 
        |> String.concat " "
      in
      Error (Duplicate_field msg))
  | Field (expr, name) -> 
      let* t1 = typecheck env expr in
      (match t1 with
      | Record lst -> 
        let typ_opt = List.find_opt (fun (field, _) -> field = name) lst in
        (match typ_opt with
        | None -> Error (Missing_field name)
        | Some (_, t2) -> Ok t2)
      | _ -> Error (Not_a_record t1))

and expct env expr expected =
  let open Result.Syntax in
  let* actual = typecheck env expr in
  if typ_equal expected actual then Ok ()
  else Error (Type_mismatch { expected; actual })

and typ_equal t1 t2 =
  match (t1, t2) with
  | (Bool, Bool) -> true
  | (Int, Int) -> true
  | (Arrow (p1, r1), Arrow (p2, r2)) ->
      (typ_equal p1 p2) && (typ_equal r1 r2)
  | (Record rec1, Record rec2) ->
      let sort_by_name (n1, _) (n2, _) = String.compare n1 n2 in
      List.equal
        (fun (n1, v1) (n2, v2) -> n1 = n2 && typ_equal v1 v2)
        (List.sort sort_by_name rec1)
        (List.sort sort_by_name rec2)
  | _ -> false
;;
