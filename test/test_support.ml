open Typ

let passed = ref 0
let failed = ref 0

exception Check_failed of string

let failf fmt = Printf.ksprintf (fun s -> raise (Check_failed s)) fmt

let check_eq ~show ~label expected actual =
  if expected <> actual then
    failf "%s\n    expected: %s\n      actual: %s"
      label (show expected) (show actual)

let check_true ~label cond =
  if not cond then failf "%s (expected true, got false)" label

let show_list show_elt xs =
  "[" ^ String.concat "; " (List.map show_elt xs) ^ "]"

let show_errors = show_list Diag.show_type_error

let show_item (it : Diag.item) =
  Printf.sprintf "{ context = [%s]; error = %s }"
    (String.concat "; " it.context)
    (Diag.show_type_error it.error)

let test name fn =
  try
    fn ();
    incr passed;
    Printf.printf "  [PASS] %s\n" name
  with
  | Check_failed msg ->
      incr failed;
      Printf.printf "  [FAIL] %s\n    %s\n" name msg
  | exn ->
      incr failed;
      Printf.printf "  [FAIL] %s (unexpected exception: %s)\n"
        name (Printexc.to_string exn)

let parse_ok src =
  match Parse.parse_string src with
  | Ok prgm -> prgm
  | Error msg -> failf "unexpected parse error: %s" msg

let typecheck_program prgm =
  Log.silent @@ fun () ->
  Diag.collect (fun () -> Typecheck.typecheck prgm)

let typecheck_src src = typecheck_program (parse_ok src)

let errors_of_src src =
  let (_, items) = typecheck_src src in
  List.map (fun (it : Diag.item) -> it.error) items

let expect_error matches src =
  let errors = errors_of_src src in
  if not (List.exists matches errors) then
    failf "Expected a matching diagnostic, received %s" (show_errors errors)

let finish () =
  Printf.printf "\nSummary: %d passed, %d failed\n" !passed !failed;
  if !failed > 0 then exit 1

let run_exhaust typs scrut_ty patterns =
  let result, items =
    Diag.collect (fun () ->
      Exhaust.check typs scrut_ty patterns)
  in
  match result with
  | Some result -> (result, items)
  | None -> failf "Exhaustiveness check exceeded error limit"
