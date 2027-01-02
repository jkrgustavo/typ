open Ast
open Utils
open Ty_env

type ctx = {
  mutable subst: Unify.subst;
  mutable next_id: int;
  (* TODO: Make these a seperate struct when refactoring the declaration passes *)
  ctors: ctor_info Env.t;
  typs: type_info Env.t;
  rigid_sub: Unify.subst;
} 

let rec has_error = function
  | TError -> true
  | Unit | Bool | Int | Float | String | TVar _ | TRigid _ -> false
  | TApp (_, args) -> List.exists has_error args
  | Arrow (param, ret) -> (has_error param) || (has_error ret)
  | Record (flds) -> List.exists (fun (_, t) -> has_error t) flds
  | Tuple vals -> List.exists has_error vals
;;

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
  let s = Unify.unify (resolve ctx expected) (resolve ctx actual) in
  ctx.subst <- Unify.compose ctx.subst s
;;


let rec verify_type (typs: type_info Env.t) (typ: typ) =
  let invalid t = Diag.error (Undeclared_type_var t); TError in
  match typ with
  | (Unit | Bool | Int | Float | String | TRigid _) as t -> t
  | Record flds -> 
      let flds' = List.map (fun (name, ty) -> (name, verify_type typs ty)) flds in
      Record flds'
  | Arrow (param, ret) -> 
      Arrow (verify_type typs param, verify_type typs ret)
  | Tuple vals -> 
      let vals' = List.map (fun ty -> verify_type typs ty) vals in
      Tuple vals'
  | TApp (name, args) as t ->
      (match Env.find_opt name typs with
      | None -> Diag.error (Unknown_type t); TError
      | Some info ->
          let (par_len, arg_len) = (List.length info.params, List.length args) in
          if par_len <> arg_len then
            (Diag.error (Arity_mismatch {expected = par_len; actual = arg_len}); TError)
          else
            TApp (name, List.map (verify_type typs) args))
  | (TVar _) as t -> invalid t
  | TError -> TError
;;

let check_annot ctx ty = 
  verify_type ctx.typs (Unify.apply_subst ctx.rigid_sub ty)

let rec check_pattern ctx (env: scheme Env.t) (pattern: pattern) (expected: typ): scheme Env.t =
  match pattern with
  | PUnit -> unify_in ctx expected Unit; env
  | PInt _ -> unify_in ctx expected Int; env
  | PBool _ -> unify_in ctx expected Bool; env
  | PString _ -> unify_in ctx expected String; env
  | PWild -> env
  | PVar name ->
      Env.add name (mono (resolve ctx expected)) env
  | PTuple subpats ->
      let elm_tys = List.map (fun _ -> fresh_tvar ctx) subpats in
      unify_in ctx expected (Tuple elm_tys);
      List.fold_left2
        (fun acc_env pat ty -> check_pattern ctx acc_env pat (resolve ctx ty))
        env subpats elm_tys
  | PCtor (name, subpats) ->
      (match Env.find_opt name ctx.ctors with
      | None -> 
          Diag.error (Unknown_ctor name); 
          List.fold_left (fun acc pat -> check_pattern ctx acc pat TError) env subpats
      | Some info ->
          let (arg_typs, ret_typ) = instantiate_ctor ctx info in
          if List.length subpats <> List.length arg_typs then 
            (let (exp, act) = (List.length arg_typs, List.length subpats) in
            Diag.error (Arity_mismatch { expected = exp; actual = act });
            List.fold_left (fun acc pat -> check_pattern ctx acc pat TError) env subpats) 
          else (
            unify_in ctx expected ret_typ;
            List.fold_left2
              (fun acc_res pat ty -> check_pattern ctx acc_res pat ty)
              env subpats arg_typs))
;;

let rec infer (ctx: ctx) (env: scheme Env.t) (expr: expr): typ = 
  Log.span (Ast.expr_label expr) @@ fun () -> 
  let inferred = 
  match expr with
  | UnitLit -> Unit
  | IntLit _ -> Int
  | FloatLit _ -> Float
  | BoolLit _ -> Bool
  | StringLit _ -> String
  | Var name -> 
      (match Env.find_opt name env with
      | Some scheme -> instantiate ctx scheme
      | None -> Diag.error (Unbound_var name); TError)
  | TupleLit vals -> 
      Tuple (List.map (fun v -> infer ctx env v) vals)
  | Add (e1, e2) -> 
      expct ctx env e1 Int;
      expct ctx env e2 Int;
      Int
  | Ctor name ->
      (match Env.find_opt name ctx.ctors with
      | None -> Diag.error (Unknown_ctor name); TError
      | Some info ->
          let (arg_typs, ret_typ) = instantiate_ctor ctx info in
          List.fold_right (fun a acc -> Arrow (a, acc)) arg_typs ret_typ)
  | Let (name, t1_opt, e1, e2) ->
      let t1 = 
        match t1_opt with
        | Some t -> 
            Diag.with_context (Printf.sprintf "let '%s'" name) @@ fun () ->
            let t = check_annot ctx t in
            expct ctx env e1 t; t
        | None -> infer ctx env e1
      in
      infer ctx (Env.add name (mono t1) env) e2
  | LetRec (name, t1, e1, e2) -> 
      let t1 = check_annot ctx t1 in
      expct ctx (Env.add name (mono t1) env) e1 t1;
      infer ctx (Env.add name (mono t1) env) e2
  | If (cond, then_e, else_e) ->
      expct ctx env cond Bool;
      let ty = infer ctx env then_e in
      expct ctx env else_e ty;
      resolve ctx ty
  | Match (scrut, arms) ->
      let (scrut_ty, scrut_err) = Diag.observe @@ fun () -> infer ctx env scrut in
      let pat_err = ref scrut_err in
      let resulting_ty = fresh_tvar ctx in
        List.iter
          (fun (pat, rhs) ->
            let (env', had_err) = 
              Diag.observe @@ fun () ->  check_pattern ctx env pat scrut_ty 
            in
            if had_err then pat_err := true;
            let arm_ty = infer ctx env' rhs in
            unify_in ctx resulting_ty arm_ty)
          arms;
      let scrut_ty =  resolve ctx scrut_ty in
      if not !pat_err && not (has_error scrut_ty) then 
        ignore @@ Exhaust.check ctx.typs scrut_ty (List.map fst arms);
      resolve ctx resulting_ty
  | Fun (name, annot, body) -> 
      let param_ty = match annot with
        | Some t -> check_annot ctx t
        | None -> fresh_tvar ctx
      in
      let body_ty = infer ctx (Env.add name (mono param_ty) env) body in
      resolve ctx (Arrow (param_ty, body_ty))
  | App (fn_e, arg_e) ->
      let fn_t = infer ctx env fn_e in
      let arg_t = infer ctx env arg_e in
      let ret_t = fresh_tvar ctx in
        (match resolve ctx fn_t with
        | TError -> TError
        | (Arrow _ | TVar _) as t -> 
            unify_in ctx t (Arrow (arg_t, ret_t));
            resolve ctx ret_t
        | other -> Diag.error (Not_a_function other); TError)
  | RecordLit lst -> 
      (match field_duplicates lst with
      | [] -> 
          let fields = List.map 
            (fun (name, expr) -> 
              let t = infer ctx env expr in 
              (name, t)) 
            lst 
          in 
          Record (sort_fields fields)
      | ds -> Diag.error (Duplicate_fields ds); TError)
  | Field (expr, field) -> 
      let t = infer ctx env expr in
      (match resolve ctx t with
      | TError -> TError
      | Record fields -> 
          (match List.assoc_opt field fields with
          | Some field_ty -> field_ty
          | None -> Diag.error (Missing_field field); TError)
      | other -> Diag.error (Not_a_record other); TError)
  in
  Log.debug "=> %s" (string_of_typ inferred);
  inferred

and expct ctx env expr expected =
  let actual = infer ctx env expr in
  unify_in ctx expected actual
;;

let collect_decls (decls : program) : scheme Env.t * ctor_info Env.t * type_info Env.t =
  List.fold_left
    (fun (env, ctors, typs) decl ->
      match decl with
      | TypeDecl { name; params; variants } ->
          if Env.mem name typs then (
            Diag.error (Duplicate_definition name);
            (env, ctors, typs))
          else
            let typs' = Env.add name { params; variants } typs in
            let ret_typ = TApp (name, List.map (fun p -> TVar p) params) in
            let ctors' =
              List.fold_left
                (fun acc (vname, arg_typs) ->
                  if Env.mem vname acc then (
                    Diag.error (Duplicate_definition vname);
                    acc)
                  else
                    Env.add vname { type_params = params; arg_typs; ret_typ } acc)
                ctors variants
            in
            (env, ctors', typs')
      | FnDecl { name; type_params; params; ret_ty; _ } ->
          if Env.mem name env then (
            Diag.error (Duplicate_definition name);
            (env, ctors, typs))
          else
            let param_tys =
              match params with
              | [] -> [Unit]
              | _ -> List.map snd params
            in
            let fn_ty = List.fold_right (fun p acc -> Arrow (p, acc)) param_tys ret_ty in
            let scheme = { vars = type_params; ty = fn_ty } in
            (Env.add name scheme env, ctors, typs))
    (Env.empty, Env.empty, Env.empty) decls

let check_decl (env: scheme Env.t) (ctors: ctor_info Env.t) (typs: type_info Env.t) decl = 
  match decl with
  | TypeDecl { name; params; variants } ->
      let rigid_sub = List.map (fun v -> (v, TRigid v)) params in
      let rigidify = Unify.apply_subst rigid_sub in
      let check_arg ty =
        let checked = verify_type typs (rigidify ty) in
        if has_error checked then TError
        else ty
      in
      Diag.with_context (Printf.sprintf "type declaration '%s'" name) @@ fun () ->
      let checked = List.map 
        (fun (vname, args) ->  
          Diag.with_context (Printf.sprintf "constructor '%s'" vname) @@ fun () ->
          (vname, List.map check_arg args))
        variants
      in
      let ret = 
        let typs' = Env.update name 
          (function
            | Some info -> Some { info with variants = checked }
            | None -> None) 
          typs 
        in
        let ctors' = List.fold_left
          (fun acc (vname, arg_typs) ->
            Env.update vname (function
              | Some info -> Some { info with arg_typs }
              | None -> None) 
            acc)
          ctors checked
        in
        Some (typs', ctors')
      in

      (* DEBUG *)
      variants
      |> List.map (fun (name, tys) -> (name, (List.map (show_typ) tys)))
      |> List.map (fun (name, tys) -> Printf.sprintf "  | %s(%s)" name (String.concat ", " tys))
      |> String.concat "\n"
      |> (fun varians -> Printf.sprintf "> type %s<%s>\n%s\n" name (String.concat ", " params) varians)
      |> (Log.debug "%s");
      ret
  | FnDecl { name; type_params; params; ret_ty; body } ->
      Diag.with_context (Printf.sprintf "fn '%s'" name) @@ fun () ->
      let rigid_sub = List.map (fun v -> (v, TRigid v)) type_params in
      let rigidify = Unify.apply_subst rigid_sub in
      let local_env =
        List.fold_left
          (fun acc (param_name, param_ty) ->
            Diag.with_context (Printf.sprintf "parameter '%s'" param_name) @@ fun () ->
              let ty = param_ty |> rigidify |> (verify_type typs) |> mono in
              Env.add param_name ty acc)
          env params
      in

      (* DEBUG *)
      let dgb_fmt = 
        params
        |> List.map (fun (name, typ) -> Printf.sprintf "%s: %s" name (string_of_typ typ))
        |> String.concat ", "
        |> (fun prms -> Printf.sprintf "fn %s(%s) -> (%s)" name prms (string_of_typ ret_ty))
      in
      Log.span dgb_fmt @@ fun () ->
        let ctx = { subst = []; next_id = 0; ctors; typs; rigid_sub } in
        expct ctx local_env body (verify_type typs @@ rigidify ret_ty);
        None
;;

(* TODO: Three passes: collect headers, check them, check signatures, then the bodies *)
let typecheck (decls: program): scheme Env.t =
  let (env, ctors, typs) = collect_decls decls in
  ignore @@ List.fold_left 
    (fun (env, ctors, typs) decl -> 
      match check_decl env ctors typs decl with
      | Some (typs', ctors') -> (env, ctors', typs')
      | None -> (env, ctors, typs))
    (env, ctors, typs) decls;
  env
;;
