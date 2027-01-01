open Typ
open Ast
open Test_support

let oversized_integer () =
  match Parse.parse_string {|fn main() -> Int = 999999999999999999999999999999|} with
  | Error _ -> ()
  | Ok _ -> failf "An out-of-range integer was accepted"

(* Check only parsing here. The generated function doesn't need to type-check. *)
let round_trip pattern () =
  let text = Ast.string_of_pattern pattern in
  let source = "fn main() -> Int = match () with | " ^ text ^ " => 0" in
  match Parse.parse_string source with
  | Ok [FnDecl { body = Match (_, [(p, _)]); _ }] when Ast.equal_pattern p pattern -> ()
  | _ -> failf "Cannot parse back %S" text

let run () =
  Printf.printf "\n=== Syntax ===\n";
  test "overflow produces a parse error" oversized_integer;
  test "printed nullary constructor parses" (round_trip (PCtor ("None", [])));
  test "printed string pattern parses" (round_trip (PString "say \"hi\""))
