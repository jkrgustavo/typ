(* [@@@warning "-26-27-32-37"] *)

open Typ

let parse_args () =
  let debug = ref false in
  let file = ref None in
  let set_file path =
    match !file with
    | None -> file := Some path
    | Some _ -> raise (Arg.Bad "expected at most one input file")
  in 
  let options = [
    ("--debug", Arg.Set debug, " Trace type checking");
    ("-", Arg.Unit (fun () -> set_file "-"), " Read from stdin (default)");
    ("--", Arg.Rest set_file, " Treat remaining args as file names");
  ] in
  Arg.parse options set_file "Usage: typ [--debug] [FILE | -]";
  (!debug, Option.value !file ~default:"-")
;;

let read_source = function
  | "-" -> In_channel.input_all stdin
  | path -> In_channel.with_open_text path In_channel.input_all
;;

let run ~debug src =
  let with_logs = if debug then Log.to_stderr else Log.silent in
  with_logs @@ fun () ->
  match Parse.parse_string src with
  | Error e -> Error [e]
  | Ok prgm ->
    let _, errs = 
      Diag.collect ~max_errors:30 (fun () -> Typecheck.typecheck prgm) 
    in
    match errs with
    | [] -> Ok (Eval.run_program prgm)
    | _ -> Error (List.map Diag.string_of_item errs)
;;

let () =
  let debug, path = parse_args () in
  try
    let src = read_source path in
    if debug then
      Printf.eprintf "Executing %s...\n%!" (if path = "-" then "<stdin>" else path);
    match run ~debug src with
    | Ok v -> print_endline @@ Eval.string_of_value v
    | Error e -> 
        List.iter prerr_endline e;
        print_endline "Program failed!";
        exit 1
  with
  | Sys_error msg | Failure msg ->
      prerr_endline ("typ: " ^ msg);
      exit 1

