open Ast

module Env = Map.Make (String)

type value =
  | VUnit
  | VInt of int
  | VFloat of float
  | VBool of bool
  | VString of string
  | VRecord of (string * value) list
  | VTuple of value list
  | VVariant of string * value list (* finished val, Some("hi") *)
  | VClosure of {
      param: string;
      body: expr;
      env: value Env.t ref; (* ref to allow top-level funcs to mutually recurse *)
    }
  | VCtor of { (* partially applied constructor *)
      name: string;
      arity: int;
      applied: value list; (* stored in reverse or appended *)
    }

let rec string_of_value = function
  | VUnit -> "()"
  | VInt n -> string_of_int n
  | VFloat f -> string_of_float f
  | VBool b -> string_of_bool b
  | VString s -> Printf.sprintf "%S" s
  | VRecord fields ->
      fields
      |> List.map (fun (k, v) -> Printf.sprintf "%s: %s" k (string_of_value v))
      |> String.concat ", "
      |> Printf.sprintf "{ %s }"
  | VTuple vals ->
      List.map string_of_value vals
      |> String.concat ", "
      |> Printf.sprintf "(%s)"

  | VVariant (name, []) -> name
  | VVariant (name, args) ->
      args
      |> List.map string_of_value
      |> String.concat ", "
      |> Printf.sprintf "%s(%s)" name
  | VClosure _ -> "<fn>"
  | VCtor { name; applied = []; _ } -> Printf.sprintf "<ctor:%s>" name
  | VCtor { name; applied; _ } ->
      applied
      |> List.map string_of_value
      |> String.concat ", "
      |> Printf.sprintf "<ctor:%s(%s)>" name
;;

type ctx = {
  ctor_arities: int Env.t ref;
}

let add_type_decl ctor_arities variants =
  List.fold_left (fun acc (vname, args) -> Env.add vname (List.length args) acc)
    ctor_arities variants
;;

let fn_decl env params body =
  let (first, rest) =
    match params with
    | (p, _) :: rest -> (p, rest)
    | [] -> ("_", [])
  in
  let inner_body =
    List.fold_right (fun (p, _) acc -> Fun (p, None, acc)) rest body
  in
    VClosure { param = first; body = inner_body; env = env }
;;

let rec match_pattern pattern value =
  match pattern, value with
  | PWild, _ -> Some []
  | PUnit, VUnit -> Some []
  | PInt a, VInt b when a = b -> Some []
  | PBool a, VBool b when a = b -> Some []
  | PString a, VString b when a = b -> Some []
  | PVar name, v -> Some [(name, v)]
  | PTuple pats, VTuple vals when List.length pats = List.length vals ->
      List.fold_left2
        (fun acc pat v ->
          match acc, match_pattern pat v with
          | Some acc, Some binds -> Some (acc @ binds)
          | _ -> None)
        (Some []) pats vals
  | PCtor (c1, pats), VVariant (c2, vals) 
    when c1 = c2 && List.length pats = List.length vals ->
      List.fold_left2 
        (fun acc pat v -> 
          match acc, match_pattern pat v with
          | Some acc, Some binds -> Some (acc @ binds)
          | _ -> None) 
        (Some []) pats vals
  | _ -> None
;;

let rec eval (env: value Env.t) (ctx: ctx) (expr: expr) =
  match expr with
  | UnitLit -> VUnit
  | IntLit n -> VInt n
  | FloatLit f -> VFloat f
  | BoolLit b -> VBool b
  | StringLit s -> VString s
  | Var name -> Env.find name env
  | If (cond, then_e, else_e) ->
      (match eval env ctx cond with
      | VBool true -> eval env ctx then_e
      | VBool false -> eval env ctx else_e
      | _ -> failwith "Internal Error, non-bool used as a condition")
  | Let (name, _, e1, e2) ->
      let v1 = eval env ctx e1 in
      eval (Env.add name v1 env) ctx e2
  | LetRec (name, _, e1, e2) -> 
      let v1 = eval env ctx e1 in
      let v1 =
        match v1 with
        | VClosure clo ->
            let rec_env = ref !(clo.env) in
            let v_rec = VClosure { clo with env = rec_env } in
            rec_env := Env.add name v_rec !rec_env;
            v_rec
        | other -> other
      in
      eval (Env.add name v1 env) ctx e2
  | Add (lhs, rhs) ->
      let lhs_v = eval env ctx lhs in
      let rhs_v = eval env ctx rhs in
      (match lhs_v, rhs_v with
      | VInt a, VInt b -> VInt (a + b)
      | _ -> failwith "Type error: add needs Ints!")
  | App (fn_e, arg_e) ->
      let fn_v = eval env ctx fn_e in
      let arg_v = eval env ctx arg_e in
      (match fn_v with
      | VClosure { param; body; env = clo_env } -> 
          eval (Env.add param arg_v !clo_env) ctx body
      | VCtor { name; arity; applied } ->
          let applied' = applied @ [arg_v] in
          if List.length applied' = arity then
            VVariant (name, applied')
          else
            VCtor { name; arity; applied = applied' }
      | _ -> failwith "Internal type error: Invalid application")
  | Ctor name ->
      let arity = Env.find name !(ctx.ctor_arities) in
      (match arity with
      | 0 -> VVariant (name, [])
      | x when x > 0 -> VCtor { name; arity; applied = [] }
      | _ -> failwith "Arity can't be less than zero")
  | RecordLit fields ->
      VRecord (List.map (fun (f_name, f_expr) -> (f_name, eval env ctx f_expr)) fields)
  | TupleLit vals ->
      VTuple (List.map (eval env ctx) vals)
  | Fun (param, _, body) -> VClosure { param; body; env = ref env }
  | Field (expr, f_name) -> 
      (match eval env ctx expr with
      | VRecord fields ->
          List.assoc f_name fields
      | _ -> failwith "Internal error: field access on a non-record")
  | Match (scrut, arms) -> 
      let v_scrut = eval env ctx scrut in
      let arm_bindings = List.fold_left 
        (fun acc (pat, rhs) ->
          if Option.is_none acc then
            match match_pattern pat v_scrut with
            | Some bindings -> Some (rhs, bindings)
            | None -> None
          else
            acc)
        None arms
      in
      (match arm_bindings with
      | None -> failwith "Internal Error: No match in pattern"
      | Some (rhs, bindings) ->
          let env' = 
            List.fold_left 
              (fun acc (name, vals) -> Env.add name vals acc) 
              env bindings 
          in
          eval env' ctx rhs
      )
;;

let run_program (ast: Ast.program) =
  let ctx = { ctor_arities = ref Env.empty; } in
  let top_env = ref Env.empty in
    List.iter
      (function
        | TypeDecl { variants; _ } -> 
            ctx.ctor_arities := add_type_decl !(ctx.ctor_arities) variants
        | FnDecl { name; params; body; _ } ->
            top_env := Env.add name (fn_decl top_env params body) !top_env)
      ast;
  match Env.find_opt "main" !top_env with
  | Some (VClosure { param; _ }) -> 
      if param <> "_" then failwith "'main' cannot take any parameters" 
      else eval !top_env ctx (App (Var "main", UnitLit))
  | _ -> failwith "No entrypoint 'main' found"
;;
