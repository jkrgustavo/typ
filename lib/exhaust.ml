(* [@@@warning "-26-27-32-37"] *)

open Ast
open Ty_env

type ctor =
  | CUnit
  | CInt of int
  (* | CFloat of float *)
  | CBool of bool
  | CString of string
  | CTuple of int
  | CApp of string
  | CMissing of (ctor * int) list
[@@deriving eq, show { with_path = false}]

type arm = pattern list
type matrix = (int * arm) list

type ctx = {
  mutable useful_arms: int list;
  typs: type_info Env.t;
}

let ctor_of_pattern = function
  | PUnit -> Some CUnit
  | PInt i -> Some (CInt i)
  | PBool b -> Some (CBool b)
  | PString s -> Some (CString s)
  | PTuple pats -> Some (CTuple (List.length pats))
  | PCtor (name, _) -> Some (CApp name)
  | PWild | PVar _ -> None
;;

let specialize (ctor: ctor) (arity: int) (matrix: matrix): matrix =
  List.filter_map (fun (i, arms) ->
    match arms with
    | [] -> None
    | p1 :: rest ->
        match p1, ctor with
        | PUnit, CUnit -> Some (i, rest)
        | PInt i1, CInt i2 when i1 = i2 -> Some (i, rest)
        | PBool b1, CBool b2 when b1 = b2 -> Some (i, rest)
        | PString s1, CString s2 when s1 = s2 -> Some (i, rest)
        | PTuple subpats, CTuple ctors when List.length subpats = ctors -> Some (i, (subpats @ rest))
        | PWild, _ | PVar _, _ -> Some (i, (List.init arity (fun _ -> PWild) @ rest))
        | PCtor (pname, subpats), CApp cname 
          when pname = cname && List.length subpats = arity -> Some (i, subpats @ rest)
        | _ -> None
    ) matrix
;;

let rec unspecialize (ctor: ctor) (arity: int) (witnesses: arm list): arm list =
  let aux arm =
    match ctor with
    | CUnit -> PUnit::arm
    | CInt i -> (PInt i)::arm
    | CBool b -> (PBool b)::arm
    | CString s -> (PString s)::arm
    | CTuple _ ->
        let args = List.take arity arm in
        let rest = List.drop arity arm in
        (PTuple args)::rest
    | CApp name ->
        let args = List.take arity arm in
        let rest = List.drop arity arm in
        (PCtor (name, args))::rest
    | CMissing _ -> failwith "[Internal error] Can't match CMissing after handling it"
  in
  match ctor with
  | CMissing [] -> List.map (fun arm -> PWild :: arm) witnesses
  | CMissing missing_ctors ->
      List.concat_map
        (fun (ctor, c_arity) ->
          let padded = 
            List.map 
              (fun arm -> List.init c_arity (fun _ -> PWild) @ arm) 
              witnesses 
          in
          unspecialize ctor c_arity padded)
        missing_ctors
  | _ -> List.map aux witnesses
;;

let collect_ctors (col : pattern list) : ctor list =
  List.fold_left (fun acc pat ->
    match ctor_of_pattern pat with
    | Some c when not (List.exists (equal_ctor c) acc) -> c :: acc
    | _ -> acc
  ) [] col
;;

let all_ctors_of_type (ctx : ctx) (typ : typ) : (ctor * typ list) list option =
  match typ with
  | Unit -> Some [(CUnit, [])]
  | Bool -> Some [(CBool true, []); (CBool false, [])]
  | Tuple tys -> Some [(CTuple (List.length tys), tys)]
  | TApp (name, args) ->
      let info = Env.find name ctx.typs in
      let sub = List.combine info.params args in
      let variants =
        List.map 
          (fun (vname, arg_tys) -> (CApp vname, List.map (Unify.apply_subst sub) arg_tys)) 
          info.variants
      in
      Some variants
  | Int | Float | String | Arrow _ | Record _ | TVar _ | TRigid _ | TError -> None

let rec usefulness (ctx: ctx) (typs: typ list) (matrix: matrix): arm list =
  match matrix, typs with
  | [], tys -> [List.map (fun _ -> PWild) tys]
  | (first_idx, _) :: _, [] ->
      if not (List.mem first_idx ctx.useful_arms) then 
        ctx.useful_arms <- (first_idx)::ctx.useful_arms;
      []
  | arms, (col_typ::rest_typs) ->
      let column = List.map (fun (_, arm) -> List.hd arm) arms in
      let wildvars = List.for_all (function PWild | PVar _ -> true | _ -> false) column in
      if wildvars then
        arms
        |> List.map (fun (i, arm) -> (i, List.drop 1 arm))
        |> usefulness ctx rest_typs
        |> unspecialize (CMissing []) 0
      else
        let present_ctors = collect_ctors column in
        let spec_list = 
          match all_ctors_of_type ctx col_typ with
          | None -> List.map (fun c -> (c, [])) present_ctors @ [(CMissing [], [])]
          | Some possible_ctors ->
            let (present, missing) = 
              List.partition 
                (fun (ctor, _) -> List.exists (equal_ctor ctor) present_ctors) 
                possible_ctors
            in
            if List.is_empty missing then present
            else
              let missing_shapes = List.map (fun (c, typs) -> (c, List.length typs)) missing in
              present @ [(CMissing missing_shapes, [])]
        in
        List.concat_map
          (fun (ctor, arg_typs) ->
            let arity = List.length arg_typs in
            arms
            |> specialize ctor arity
            |> usefulness ctx (arg_typs @ rest_typs)
            |> unspecialize ctor arity)
          spec_list
;;

let check (typs: type_info Env.t) (scrut_typ: typ) (patts: pattern list) =
  let ctx = { useful_arms = []; typs; } in
  let matrix = List.mapi (fun i pat -> (i, [pat])) patts in
  let missing = usefulness ctx [scrut_typ] matrix |> List.map List.hd in
  let redundant = 
    patts
    |> List.mapi (fun i pat -> (i, pat) )
    |> List.filter (fun (i, _) -> not (List.mem i ctx.useful_arms) )
    |> List.map (fun (_, pat) -> pat)
  in
  if not (List.is_empty missing) then 
    Diag.error (Non_exhaustive_match { scrutinee = scrut_typ; missing });
  if not (List.is_empty redundant) then
    Diag.error (Redundant_pattern { scrutinee = scrut_typ; redundant });
  (missing, redundant)
;;
