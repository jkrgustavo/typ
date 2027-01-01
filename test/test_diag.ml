open Typ
open Test_support

let run () =
  Printf.printf "\n=== Diag ===\n";

  test "with_context stacks outer-to-inner labels and resumes execution" (fun () ->
    let (res, items) =
      Diag.collect (fun () ->
        Diag.with_context "fn 'main'" (fun () ->
          Diag.with_context "let 'x'" (fun () ->
            Diag.error (Unbound_var "missing"));
          42))
    in
    check_eq ~show:(fun o -> Option.fold ~none:"None" ~some:string_of_int o)
      ~label:"resumed return value" (Some 42) res;
    check_eq ~show:(show_list show_item) ~label:"enriched diagnostic"
      [{ Diag.context = ["fn 'main'"; "let 'x'"]; error = Unbound_var "missing" }]
      items);

  test "collect stops early when max_errors is reached" (fun () ->
    let reached_after_limit = ref false in
    let (res, items) =
      Diag.collect ~max_errors:2 (fun () ->
        Diag.error (Unbound_var "e1");
        Diag.error (Unbound_var "e2");
        reached_after_limit := true;
        Diag.error (Unbound_var "e3"))
    in
    check_true ~label:"aborted before e3" (not !reached_after_limit);
    check_true ~label:"result is None on cutoff" (Option.is_none res);
    check_eq ~show:string_of_int ~label:"error count" 2 (List.length items))
