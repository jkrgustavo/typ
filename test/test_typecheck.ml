open Typ
open Ast
open Test_support

let occurs_check () =
  expect_error (function Diag.Infinite_type _ -> true | _ -> false)
    {|fn main() -> Int = let f = fn(x) => x(x); 0|}

let duplicate_type () =
  expect_error (fun _ -> true) {|
    type T = A
    type T = B
    fn main() -> Int = match A with | B => 0
  |}

let unknown_payload () =
  expect_error (function Diag.Unknown_type _ -> true | _ -> false) {|
    type Box = Box(Missing)
    fn read(b: Box) -> Int = match b with | Box(_) => 0
  |}

let wrong_arity () =
  expect_error (function Diag.Arity_mismatch _ -> true | _ -> false) {|
    type Option<a> = None | Some(a)
    type Box = Box(Option)
    fn read(b: Box) -> Int = match b with | Box(_) => 0
  |}

let run () =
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
      (errors_of_src src));

  test "self-application triggers the occurs check during inference" occurs_check;
  test "reject a redefined type before evaluation" duplicate_type;
  test "diagnose an unknown payload type without crashing" unknown_payload;
  test "diagnose wrong payload arity without crashing" wrong_arity;

  test "type checker reports the missing Option constructor" (fun () ->
    check_eq ~show:show_errors ~label:"coverage diagnostic"
      [Diag.Non_exhaustive_match {
        scrutinee = TApp ("Option", [Int]);
        missing = [PCtor ("None", [])]
      }]
      (errors_of_src {|
        type Option<a> = Some(a) | None
        fn get(o: Option<Int>) -> Int = match o with | Some(x) => x
      |}))
