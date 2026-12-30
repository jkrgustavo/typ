open Typ
open Ast

(* --- Minimal test harness --- *)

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

(* --- Helpers --- *)

let run_unify t1 t2 =
  let (sub_opt, items) = Diag.collect (fun () -> Unify.unify t1 t2) in
  let sub = Option.value sub_opt ~default:[] in
  let errs = List.map (fun (it : Diag.item) -> it.error) items in
  (sub, errs)

let parse_ok src =
  match Parse.parse_string src with
  | Ok prgm -> prgm
  | Error msg -> failf "unexpected parse error: %s" msg

let typecheck_src src =
  let prgm = parse_ok src in
  Log.silent @@ fun () ->
  Diag.collect (fun () -> Typecheck.typecheck prgm)

let errors_of_src src =
  let (_, items) = typecheck_src src in
  List.map (fun (it : Diag.item) -> it.error) items

(* --- 1. Unify unit tests --- *)

let unify_tests () =
  Printf.printf "\n=== Unify ===\n";

  test "binds TVar and applies substitution" (fun () ->
    let (sub, errs) = run_unify (TVar "?t0") Int in
    check_eq ~show:show_errors ~label:"no errors" [] errs;
    check_eq ~show:show_typ ~label:"resolved ?t0"
      (Arrow (Int, Bool))
      (Unify.apply_subst sub (Arrow (TVar "?t0", Bool))));

  test "composes substitutions transitively across arrows" (fun () ->
    (* (?a -> ?a) unified with (Int -> ?b) should solve both ?a = Int and ?b = Int *)
    let lhs = Arrow (TVar "?a", TVar "?a") in
    let rhs = Arrow (Int, TVar "?b") in
    let (sub, errs) = run_unify lhs rhs in
    check_eq ~show:show_errors ~label:"no errors" [] errs;
    check_eq ~show:show_typ ~label:"?a solved" Int (Unify.apply_subst sub (TVar "?a"));
    check_eq ~show:show_typ ~label:"?b solved" Int (Unify.apply_subst sub (TVar "?b")));

  test "unifies records regardless of field order" (fun () ->
    let r1 = Record [("y", Bool); ("x", Int)] in
    let r2 = Record [("x", TVar "?x"); ("y", TVar "?y")] in
    let (sub, errs) = run_unify r1 r2 in
    check_eq ~show:show_errors ~label:"no errors" [] errs;
    check_eq ~show:show_typ ~label:"?x" Int (Unify.apply_subst sub (TVar "?x"));
    check_eq ~show:show_typ ~label:"?y" Bool (Unify.apply_subst sub (TVar "?y")));

  test "record shape mismatch emits error but still unifies shared fields" (fun () ->
    let r1 = Record [("x", Int); ("extra", Bool)] in
    let r2 = Record [("x", TVar "?x")] in
    let (sub, errs) = run_unify r1 r2 in
    check_eq ~show:show_errors ~label:"shape mismatch"
      [Diag.Type_mismatch { expected = r1; actual = r2 }]
      errs;
    check_eq ~show:show_typ ~label:"shared field ?x still unified"
      Int (Unify.apply_subst sub (TVar "?x")));

  test "occurs check catches infinite types and binds TError" (fun () ->
    let self_arrow = Arrow (TVar "?t0", Int) in
    let (sub, errs) = run_unify (TVar "?t0") self_arrow in
    check_eq ~show:show_errors ~label:"infinite type error"
      [Diag.Infinite_type ("?t0", self_arrow)]
      errs;
    check_eq ~show:show_typ ~label:"poisoned with TError"
      TError (Unify.apply_subst sub (TVar "?t0")));

  test "rigid type variables only unify with themselves" (fun () ->
    let (_, same_errs) = run_unify (TRigid "a") (TRigid "a") in
    check_eq ~show:show_errors ~label:"same TRigid" [] same_errs;

    let (_, concrete_errs) = run_unify (TRigid "a") Int in
    check_eq ~show:show_errors ~label:"TRigid vs Int"
      [Diag.Type_mismatch { expected = TRigid "a"; actual = Int }]
      concrete_errs;

    let (_, other_rigid_errs) = run_unify (TRigid "a") (TRigid "b") in
    check_eq ~show:show_errors ~label:"TRigid a vs TRigid b"
      [Diag.Type_mismatch { expected = TRigid "a"; actual = TRigid "b" }]
      other_rigid_errs);

  test "TError unifies silently to suppress cascading errors" (fun () ->
    let (_, errs1) = run_unify TError Int in
    let (_, errs2) = run_unify (Record [("a", Int)]) TError in
    check_eq ~show:show_errors ~label:"TError lhs" [] errs1;
    check_eq ~show:show_errors ~label:"TError rhs" [] errs2)

(* --- 2. Diag effect-handler unit tests --- *)

let diag_tests () =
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

(* --- 3. Typecheck internal unit tests --- *)

let typecheck_tests () =
  Printf.printf "\n=== Typecheck ===\n";

  test "collects polymorphic schemes and Unit-thunk signature in returned Env" (fun () ->
    let src = {|
      fn pair_map<a, b>(f: a -> b, x: a) -> (b, b) = (f(x), f(x)) ;;
      fn thunk() -> Int = 10 ;;
    |} in
    let (env_opt, items) = typecheck_src src in
    check_eq ~show:(show_list show_item) ~label:"no errors" [] items;
    let env = Option.get env_opt in
    check_eq ~show:Ty_env.show_scheme ~label:"pair_map scheme"
      { Ty_env.vars = ["a"; "b"];
        ty = Arrow (Arrow (TVar "a", TVar "b"),
                    Arrow (TVar "a", Tuple [TVar "b"; TVar "b"])) }
      (Ty_env.Env.find "pair_map" env);
    check_eq ~show:Ty_env.show_scheme ~label:"thunk scheme"
      { Ty_env.vars = []; ty = Arrow (Unit, Int) }
      (Ty_env.Env.find "thunk" env));

  test "per-lookup instantiation allows polymorphic self-application" (fun () ->
    let src = {|
      fn id<a>(x: a) -> a = x ;;
      fn use() -> Int = {
        let f = id(id);
        f(7)
      } ;;
    |} in
    check_eq ~show:show_errors ~label:"id(id)(7) typechecks" [] (errors_of_src src));

  test "rejects escaping/misused rigid type parameter" (fun () ->
    let src = {|
      fn bad<a>(x: a) -> Int = x ;;
    |} in
    check_eq ~show:show_errors ~label:"rigid mismatch"
      [Diag.Type_mismatch { expected = Int; actual = TRigid "a" }]
      (errors_of_src src));

  test "reports exact structured errors across records, ctors, and annotations" (fun () ->
    check_eq ~show:show_errors ~label:"duplicate record fields"
      [Diag.Duplicate_fields ["x"]]
      (errors_of_src "fn f() -> Int = { let r = { x: 1, x: 2 }; 0 } ;;");

    check_eq ~show:show_errors ~label:"missing record field"
      [Diag.Missing_field "z"]
      (errors_of_src "fn f() -> Int = { let r = { x: 1 }; r.z } ;;");

    check_eq ~show:show_errors ~label:"constructor pattern arity mismatch"
      [Diag.Arity_mismatch { expected = 1; actual = 2 }]
      (errors_of_src {|
        type Opt<a> = | Some(a) | None ;;
        fn f(o: Opt<Int>) -> Int = match o with | Some(x, y) => x | None => 0 ;;
      |});

    check_eq ~show:show_errors ~label:"undeclared type var in annotation"
      [Diag.Undeclared_type_var (TVar "ghost")]
      (errors_of_src "fn f(x: ghost) -> Int = 0 ;;"));

  test "recovers from TError to collect multiple errors in one pass" (fun () ->
    let src = {|
      fn f() -> Int = {
        let a = missing_one;
        let b = missing_two;
        true
      } ;;
    |} in
    check_eq ~show:show_errors ~label:"all three independent errors collected"
      [ Diag.Unbound_var "missing_one";
        Diag.Unbound_var "missing_two";
        Diag.Type_mismatch { expected = Int; actual = Bool } ]
      (errors_of_src src))

let exhaust_tests () =
  Printf.printf "\n=== Exhaust ===\n";
  let opt_typs =
    Ty_env.Env.singleton "Option"
      { Ty_env.params = ["a"]; variants = [("Some", [TVar "a"]); ("None", [])] }
  in
  test "Option match missing None is non-exhaustive" (fun () ->
    let (_, items) =
      Diag.collect (fun () ->
        Exhaust.check opt_typs (TApp ("Option", [Int])) [PCtor ("Some", [PVar "x"])])
    in
    check_true ~label:"emits non-exhaustive error" (items <> []))

let () =
  unify_tests ();
  diag_tests ();
  typecheck_tests ();
  exhaust_tests ();
  Printf.printf "\nSummary: %d passed, %d failed\n" !passed !failed;
  if !failed > 0 then exit 1
