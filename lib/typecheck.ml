open Ast
open Utils

module Env = Map.Make (String)

type scheme = { 
  vars: string list; 
  ty: typ 
} [@@deriving show { with_path = false }]
type ctor_info = {
  type_params: string list;
  arg_typs: typ list;
  ret_typ: typ;
} [@@deriving show { with_path = false }]

type ctx = {
  mutable subst: Unify.subst;
  mutable next_id: int;
  ctors: ctor_info Env.t;
} 

let fresh_tvar ctx =
  let id = ctx.next_id in
  ctx.next_id <- id + 1;
  TVar (Printf.sprintf "?t%d" id)
;;

let mono ty = { vars = []; ty }

let instantiate ctx scheme =
  let sub = List.map (fun v -> (v, fresh_tvar ctx)) scheme.vars in
  Unify.apply_subst sub scheme.ty
;;

let instantiate_ctor ctx info =
  let sub = List.map (fun v -> (v, fresh_tvar ctx)) info.type_params in
  let arg_typs = List.map (Unify.apply_subst sub) info.arg_typs in
  let ret_typ = Unify.apply_subst sub info.ret_typ in
  (arg_typs, ret_typ)

let resolve ctx ty = Unify.apply_subst ctx.subst ty

let unify_in ctx expected actual =
  let open Result.Syntax in
  let+ s = Unify.unify (resolve ctx expected) (resolve ctx actual) in
  ctx.subst <- Unify.compose ctx.subst s
;;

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

let rec check_pattern (ctx: ctx) (env: scheme Env.t) (pattern: pattern) (expected: typ): (scheme Env.t, type_error) result =
  let open Result.Syntax in
  match pattern with
  | PUnit -> let+ () = unify_in ctx expected Unit in env
  | PInt _ -> let+ () = unify_in ctx expected Int in env
  | PBool _ -> let+ () = unify_in ctx expected Bool in env
  | PString _ -> let+ () = unify_in ctx expected String in env
  | PWild -> Ok env
  | PVar name ->
      Ok (Env.add name (mono (resolve ctx expected)) env)
  | PCtor (name, subpats) ->
      (match Env.find_opt name ctx.ctors with
      | None -> Error (Unknown_ctor name)
      | Some info ->
          let (arg_typs, ret_typ) = instantiate_ctor ctx info in
          if List.length subpats <> List.length arg_typs then
            Error (Arity_mismatch { expected = List.length arg_typs; actual = List.length subpats })
          else
            let* () = unify_in ctx expected ret_typ in
            List.fold_left2
              (fun acc_res pat ty ->
                let* e = acc_res in 
                check_pattern ctx e pat ty)
              (Ok env) subpats arg_typs)
;;

let rec infer (ctx: ctx) (env: scheme Env.t) : expr -> (typ, type_error) result = 
  let open Result.Syntax in
  function
  | UnitLit -> Ok Unit
  | IntLit _ -> Ok Int
  | FloatLit _ -> Ok Float
  | BoolLit _ -> Ok Bool
  | StringLit _ -> Ok String
  | Var name -> 
      (match Env.find_opt name env with
      | Some scheme -> Ok (instantiate ctx scheme)
      | None -> Error (Unbound_var name))
  | Add (e1, e2) -> 
      let* () = expct ctx env e1 Int in
      let+ () = expct ctx env e2 Int in
      Int
  | Ctor name ->
      (match Env.find_opt name ctx.ctors with
      | None -> Error (Unknown_ctor name)
      | Some info ->
          let (arg_typs, ret_typ) = instantiate_ctor ctx info in
          Ok (List.fold_right (fun a acc -> Arrow (a, acc)) arg_typs ret_typ))
  | Let (name, e1, e2) ->
      let* t1 = infer ctx env e1 in
      infer ctx (Env.add name (mono t1) env) e2
  | LetRec (name, e1, t1, e2) -> 
      let* () = expct ctx (Env.add name (mono t1) env) e1 t1 in
      infer ctx (Env.add name (mono t1) env) e2
  | If (cond, then_e, else_e) ->
      let* () = expct ctx env cond Bool in
      let* ty = infer ctx env then_e in
      let+ () = expct ctx env else_e ty in
      resolve ctx ty
  | Match (scrut, arms) ->
      let* scrut_ty = infer ctx env scrut in
      let resulting_ty = fresh_tvar ctx in
      let* () =
        List.fold_left
          (fun acc_res (pat, rhs) ->
            let* () = acc_res in
            let* env' = check_pattern ctx env pat scrut_ty in
            let* arm_ty = infer ctx env' rhs in
            unify_in ctx resulting_ty arm_ty)
          (Ok ()) arms
      in
      Ok (resolve ctx resulting_ty)
  | Fun (name, annot, body) -> 
      let param_ty = match annot with
        | Some t -> t
        | None -> fresh_tvar ctx
      in
      let+ body_ty = infer ctx (Env.add name (mono param_ty) env) body in
      resolve ctx (Arrow (param_ty, body_ty))
  | App (fn_e, arg_e) ->
      let* fn_t = infer ctx env fn_e in
      let* arg_t = infer ctx env arg_e in
      let ret_t = fresh_tvar ctx in
      let+ () =
        match resolve ctx fn_t with
        | (Arrow _ | TVar _) as t -> unify_in ctx t (Arrow (arg_t, ret_t))
        | other -> Error (Not_a_function other)
      in resolve ctx ret_t
  | RecordLit lst -> 
      (match field_duplicates lst with
      | [] -> 
          let+ fields = result_map
            (fun (name, expr) -> 
              let+ t = infer ctx env expr in 
              (name, t)) 
            lst 
          in 
          Record (sort_fields fields)
      | ds -> Error (Duplicate_fields ds))
  | Field (expr, field) -> 
      let* t = infer ctx env expr in
      (match resolve ctx t with
      | Record fields -> 
          (match List.assoc_opt field fields with
          | Some field_ty -> Ok field_ty
          | None -> Error (Missing_field field))
      | other -> Error (Not_a_record other))

and expct ctx env expr expected =
  let open Result.Syntax in
  let* actual = infer ctx env expr in
  unify_in ctx expected actual
;;

let collect_decls (decls: program): scheme Env.t * ctor_info Env.t =
    List.fold_left
      (fun (env, ctors) decl ->
        match decl with
        | TypeDecl { name; params; variants } ->
            let ret_typ = TApp (name, List.map (fun p -> TVar p) params) in
            let ctors' =
              List.fold_left
                (fun acc (vname, arg_typs) ->
                  Env.add vname { type_params = params; arg_typs; ret_typ } acc)
                ctors variants
            in
            (env, ctors')
        | FnDecl { name; type_params; params; ret_ty; _ } -> 
            let param_tys =
              match params with
              | [] -> [Unit]
              | _ -> List.map snd params
            in
            let fn_ty = List.fold_right (fun p acc -> Arrow (p, acc)) param_tys ret_ty in
            let scheme = { vars = type_params; ty = fn_ty } in
            (Env.add name scheme env, ctors)
      )
      (Env.empty, Env.empty) decls
;;

let check_decl (env: scheme Env.t) (ctors: ctor_info Env.t) = function
  | TypeDecl _ -> Ok ()
  | FnDecl { name; type_params; params; ret_ty; body } ->
      let rigid_sub = List.map (fun v -> (v, TRigid v)) type_params in
      let rigidify = Unify.apply_subst rigid_sub in
      let local_env =
        List.fold_left
          (fun acc (param_name, param_ty) ->
            Env.add param_name (mono (rigidify param_ty)) acc)
          env params
      in
      let ctx = { subst = []; next_id = 0; ctors } in
      expct ctx local_env body (rigidify ret_ty)
      |> Result.map_error (fun err -> (name, err))
;;

let typecheck (decls: program): (scheme Env.t, string * type_error) result =
  let open Result.Syntax in
  let (env, ctors) = collect_decls decls in
  let+ _ = result_map (check_decl env ctors) decls in
  env
;;
