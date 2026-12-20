[@@@warning "-26-27-32-37"]

open Typ
open Parse

let read_source () =
  match Sys.argv with
  | [| _ |] | [| _; "-" |] -> ("<stdin>", In_channel.input_all stdin)
  | [| _; path |] -> (path, In_channel.with_open_text path In_channel.input_all)
  | _ -> prerr_endline "usage: typ [FILE]"; exit 2
;;

let run ?(with_trace = true) src =
  let with_logs = if with_trace then Log.to_stderr else Log.silent in
  with_logs @@ fun () ->
  match parse_string src with
  | Error e -> Error [e]
  | Ok prgm ->
    let (envs_opt, errs) = 
      Diag.collect ~max_errors:30 (fun () -> Typecheck.typecheck prgm) 
    in
    if errs <> [] then
      Error (List.map (Diag.string_of_item) errs)
    else 
      Ok (Eval.run_program prgm)


;;

let () =
  let (src, prgm_src) = read_source () in
  print_endline ("Executing " ^ src ^ "...");
  match run prgm_src with
  | Ok v -> print_endline @@ Eval.string_of_value v
  | Error e -> 
      List.iter (print_endline) e;
      print_endline "Program failed!"

