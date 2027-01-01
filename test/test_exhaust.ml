open Typ
open Ast
open Test_support

let run_exhaust typs scrutinee patterns =
  let result, items =
    Diag.collect (fun () -> Exhaust.check typs scrutinee patterns)
  in
  let actual = List.map (fun (item : Diag.item) -> item.error) items in
  match result with
  | None -> failf "Diagnostic limit reached: %s" (show_errors actual)
  | Some (missing, redundant) ->
      let expected =
        (if missing = [] then []
         else [Diag.Non_exhaustive_match { scrutinee; missing }])
        @ (if redundant = [] then []
           else [Diag.Redundant_pattern { scrutinee; redundant }])
      in
      check_eq ~show:show_errors
        ~label:("diagnostics for " ^ show_list string_of_pattern patterns)
        expected actual;
      (missing, redundant)

let bool_pairs () =
  let pairs make xs =
    List.concat_map (fun a -> List.map (fun b -> make a b) xs) xs
  in
  let inputs = pairs (fun a b -> Eval.VTuple [a; b])
      [Eval.VBool true; Eval.VBool false] in
  let patterns = pairs (fun a b -> PTuple [a; b])
      [PBool true; PBool false; PWild] in
  let covers p v = Option.is_some (Eval.match_pattern p v) in
  let describe_patterns ps =
    "[" ^ String.concat ", " (List.map Ast.string_of_pattern ps) ^ "]"
  in
  let verify arms =
    let missing, redundant =
      run_exhaust Ty_env.Env.empty (Tuple [Bool; Bool]) arms
    in
    let remaining = ref inputs in
    let expected_redundant =
      List.filter (fun p ->
        let matched, rest = List.partition (covers p) !remaining in
        remaining := rest;
        matched = []) arms
    in
    let predicted =
      List.filter (fun v -> List.exists (fun p -> covers p v) missing) inputs
    in
    if predicted <> !remaining || redundant <> expected_redundant then
      failf "Checker and evaluator disagree on %s" (describe_patterns arms)
  in
  let rec enumerate budget arms =
    verify arms;
    if budget > 0 then
      List.iter (fun p -> enumerate (budget - 1) (p :: arms)) patterns
  in
  enumerate 3 []

let compact_witness () =
  let fields = List.init 8 (fun _ -> Bool) in
  let wildcards = List.init 7 (fun _ -> PWild) in
  let missing, redundant =
    run_exhaust Ty_env.Env.empty (Tuple fields)
      [PTuple (wildcards @ [PBool true])]
  in
  let show = show_list string_of_pattern in
  check_eq ~show ~label:"one compact witness"
    [PTuple (wildcards @ [PBool false])] missing;
  check_eq ~show ~label:"redundant" [] redundant

let run () =
  Printf.printf "\n=== Exhaust ===\n";
  let opt_typs =
    Ty_env.Env.singleton "Option"
      { Ty_env.params = ["a"]; variants = [("Some", [TVar "a"]); ("None", [])] }
  in
  test "Option match missing None is non-exhaustive" (fun () ->
    let missing, redundant =
      run_exhaust opt_typs (TApp ("Option", [Int])) [PCtor ("Some", [PVar "x"])]
    in
    let show = show_list string_of_pattern in
    check_eq ~show ~label:"missing" [PCtor ("None", [])] missing;
    check_eq ~show ~label:"redundant" [] redundant);

  test "820 ordered pattern lists on Boolean pairs" bool_pairs;
  test "wildcard columns give one compact witness" compact_witness
