[@@@warning "-26-27-32-37"]

open Typ
open Parse

let read_source () =
  match Sys.argv with
  | [| _ |] | [| _; "-" |] -> ("<stdin>", In_channel.input_all stdin)
  | [| _; path |] -> (path, In_channel.with_open_text path In_channel.input_all)
  | _ -> prerr_endline "usage: typ [FILE]"; exit 2
;;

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
  let (src, prgm_src) = read_source () in
  print_endline ("Executing " ^ src ^ "...");
  match ast prgm_src with
  | Error e -> Printf.printf "[PARSING ERROR] '%s'" e
  | Ok expr ->
      (match typs expr with
      | Error (s, e) -> Printf.printf "[TYPECHECK ERROR] [%s] '%s'" s (Ast.string_of_error e)
      | Ok () -> 
          Typ.Eval.run_program expr
          |> Typ.Eval.string_of_value
          |> print_endline)
  

