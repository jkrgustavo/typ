[@@@warning "-26-27-32-37"]

open Typ
open Parse

let prgm_src = 
{|
type Option<a> =
  | Some(a)
  | None
;;

type Pair<a, b> =
  | Pair(a, b)
;;

fn id<a>(x: a) -> a = x ;;

fn add(x: Int, y: Int) -> Int = x + y ;;

fn apply<a, b> (f: a -> b) (x: a) -> b = f x ;;

fn map_option<a, b>(f: a -> b, opt: Option<a>) -> Option<b> =
  match opt with
  | Some(x) => Some (f x)
  | None    => None
;;

fn start (flag: Bool) (n: Int) -> Int =
  if flag then n else helper (n + 1)
;;

fn helper(n: Int) -> Int =
  start true n
;;

fn main() -> Option<Pair<Bool, Int>> =
  let pt = { x: id 10, y: id(20) };
  let add10 = add 10;
  let add5 = add(5);
  let sum = add (add10 pt.x) (add5 pt.y);
  let inc = fn x => x + 1;
  let pair_sum = fn x y => x + y;
  let thunk = fn () => pair_sum(sum, inc 1);
  let opt_val = apply Some (thunk ());
  let make_true_pair = Pair true;
  let tag_opt = map_option make_true_pair;
  tag_opt opt_val
;;
|}

let ast prgm = 
  let open Result.Syntax in
  let+ prgm = parse_string prgm in
  prgm
  |> List.map Ast.show_decl
  |> String.concat "\n\n"
  |> print_endline;
  print_endline "";
  prgm
;;

let typs prgm =
  let open Result.Syntax in
  let+ typs = Typecheck.typecheck prgm in
  typs
  |> Typecheck.Env.to_list
  |> List.map (fun (str, sch) -> Printf.sprintf "[%s]\n%s\n" str (Typecheck.show_scheme sch))
  |> String.concat "\n"
  |> print_endline
;;

let () =
  match ast prgm_src with
  | Error e -> Printf.printf "[PARSING ERROR] '%s'" e
  | Ok expr ->
      (match typs expr with
      | Error (s, e) -> Printf.printf "[TYPECHECK ERROR] [%s] '%s'" s (Ast.string_of_error e)
      | Ok () -> 
          Typ.Eval.run_program expr
          |> Typ.Eval.string_of_value
          |> print_endline)
  

