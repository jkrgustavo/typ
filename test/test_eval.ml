open Typ
open Test_support

let run () =
  Printf.printf "\n=== Evaluation ===\n";
  test "lexical scope, generic functions and nested patterns" (fun () ->
    let program = parse_ok {|
        type Option<a> = None | Some(a)
        fn id<a>(x: a) -> a = x
        fn main() -> Int =
          let n = 40;
          let add = fn(x) => n + x;
          let n = 0;
          match Some(id(true)) with
          | Some(true) => add(id(2))
          | Some(false) => n
          | None => n
      |} in
    let result, errors = typecheck_program program in
    check_eq ~show:(show_list show_item) ~label:"type errors" [] errors;
    check_true ~label:"type checking completed" (Option.is_some result);
    check_eq ~show:Eval.string_of_value ~label:"result"
      (Eval.VInt 42) (Eval.run_program program))
