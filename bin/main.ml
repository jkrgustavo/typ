[@@@warning "-26-27-32-37"]

open Typ
open Parse

let prgm_src = 
{|type Option<a> =
  | Some(a)
  | None
;;

fn id<a>(x: a) -> a =
  x
;;

fn wrap<a>(x: a) -> Option<a> =
  Some(x)
;;

// Mutual recursion (calls `helper` before it's defined)
fn start(flag: Bool, n: Int) -> Int =
  if flag then n else helper(n + 1)
;;

fn helper(n: Int) -> Int =
  start(true, n)
;;

fn main() -> Option<Int> =
  let pt = { x: id(10), y: 20 };
  let ok = id(true);
  let inc = fn(n) => n + 1;
  let sum = inc(pt.x + pt.y);
  if ok then wrap(sum) else None
;;|}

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
      | Ok () -> ())
  

