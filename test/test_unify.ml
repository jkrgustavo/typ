open Typ
open Ast
open Test_support

let run_unify t1 t2 =
  let (sub_opt, items) = Diag.collect (fun () -> Unify.unify t1 t2) in
  let sub = Option.value sub_opt ~default:[] in
  let errs = List.map (fun (it : Diag.item) -> it.error) items in
  (sub, errs)

let run () =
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
