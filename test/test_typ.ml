open Typ.Ast


let positive_test = ({|
type Option<a> =
  | Some(a)
  | None
;;

type Pair<a, b> =
  | Pair(a, b)
;;

fn id<a>(x: a) -> a = x ;;

fn add(x: Int, y: Int) -> Int = x + y ;;

fn apply<a, b> (f: a -> b) (x: a) -> b = f x ;;

fn map_option<a, b>(f: a -> b, opt: Option<a>) -> Option<b> =
  match opt with
  | Some(x) => Some (f x)
  | None    => None
;;

fn start (flag: Bool) (n: Int) -> Int =
  if flag then n else helper (n + 1)
;;

fn helper(n: Int) -> Int =
  start true n
;;

fn main() -> Option<Pair<Bool, Int>> =
  let pt = { x: id 10, y: id(20) };
  let add10 = add 10;
  let add5 = add(5);
  let sum = add (add10 pt.x) (add5 pt.y);
  let inc = fn x => x + 1;
  let pair_sum = fn x y => x + y;
  let thunk = fn () => pair_sum(sum, inc 1);
  let opt_val = apply Some (thunk ());
  let make_true_pair = Pair true;
  let tag_opt = map_option make_true_pair;
  tag_opt opt_val
;;
|}, "Positive test")

let negative_tests = [
  ({|fn add(x: Int, y: Int) -> Int = x + y ;;
fn bad() -> Int = add 1 2 3 ;;|}, 
  Not_a_function Int, "Too many args");
  
  ({|fn add(x: Int, y: Int) -> Int = x + y ;;
fn bad() -> Int = add 1 ;;|}, 
  Type_mismatch { expected = Int; actual = Arrow (Int, Int)}, "Forgotten arg");

  ({|fn add(x: Int, y: Int) -> Int = x + y ;;
fn bad() -> Int -> Int = add true ;;|}, 
  Type_mismatch { expected = Int; actual = Bool }, "Wrong type in partial app");

  ({|type Option<a> = | Some(a) | None ;;
fn bad(o: Option<Int>) -> Int =
  match o with
  | Some(x) => x
  | None    => true
;;|}, 
  Type_mismatch { expected = Int; actual = Bool }, "Match arm type mismatch");

  ({|type Option<a> = | Some(a) | None ;;
fn bad(o: Option<Int>) -> Int =
  match o with
  | Some => 1
  | None => 0
;;|}, 
  Arity_mismatch { expected = 1; actual = 0}, "Constructor pattern arity mismatch");
]

type test_err =
  | Parse_err of string
  | Type_error of string * type_error
[@@deriving show { with_path = false }]


let run_test str =
  let open Result.Syntax in
  let* program =
    Typ.Parse.parse_string str |> Result.map_error (fun e -> Parse_err e)
  in
  let+ _ = 
    Typ.Typecheck.typecheck program |> Result.map_error (fun (fn, e) -> Type_error (fn, e))
  in
  ()
;;


let () =
  let failed = ref false in
  let (pos, name) = positive_test in
  (match run_test pos with
  | Ok () -> Printf.printf "[%s]: PASS\n" name
  | Error (Parse_err e) -> 
      Printf.printf "[%s] FAIL, '%s'\n" name e;
      failed := true
  | Error e -> 
      Printf.printf "[%s] FAIL, got type error somehow: %s\n" name (show_test_err e); 
      failed := true);

  List.iter
    (fun (negative, expected, name) -> 
      match run_test negative with
      | Ok () -> 
          Printf.printf "[%s]: FAIL; Shouldnt've passed. Expected: '%s'\n" 
            name (string_of_error expected);
            failed := true
      | Error (Type_error (_, actual)) when actual = expected -> 
            Printf.printf "[%s]: PASS\n" name 
      | Error e -> 
          Printf.printf "[%s]: FAIL. Wrong error: '%s'\n" name (show_test_err e);
          failed := true)
    negative_tests;

    if !failed then exit 1
