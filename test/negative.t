Each of these programs should be rejected by the type checker, with a nonzero exit code.

Too many args: add 1 2 3. Expect Not_a_function Int.

  $ typ files/negative/too_many_args.lang
  Executing files/negative/too_many_args.lang...
  FnDecl {name = "add"; type_params = []; params = [("x", Int); ("y", Int)];
    ret_ty = Int; body = (Add ((Var "x"), (Var "y")))}
  
  FnDecl {name = "bad"; type_params = []; params = [("_", Unit)]; ret_ty = Int;
    body =
    (App ((App ((App ((Var "add"), (IntLit 1))), (IntLit 2))), (IntLit 3)))}
  
  [TYPECHECK ERROR] [bad] '[Not a function] Expected a function, found type 'Int''

Forgotten arg: add 1 where an Int is expected. Expect a mismatch, expected Int, got Int -> Int.

  $ typ files/negative/forgotten_arg.lang
  Executing files/negative/forgotten_arg.lang...
  FnDecl {name = "add"; type_params = []; params = [("x", Int); ("y", Int)];
    ret_ty = Int; body = (Add ((Var "x"), (Var "y")))}
  
  FnDecl {name = "bad"; type_params = []; params = [("_", Unit)]; ret_ty = Int;
    body = (App ((Var "add"), (IntLit 1)))}
  
  [TYPECHECK ERROR] [bad] '[Type mismatch] Expected: 'Int', got: 'Int -> Int''

Wrong type in partial app: add true. Expect a mismatch, expected Int, got Bool.

  $ typ files/negative/wrong_typ_partial_app.lang
  Executing files/negative/wrong_typ_partial_app.lang...
  FnDecl {name = "add"; type_params = []; params = [("x", Int); ("y", Int)];
    ret_ty = Int; body = (Add ((Var "x"), (Var "y")))}
  
  FnDecl {name = "bad"; type_params = []; params = [("_", Unit)];
    ret_ty = (Arrow (Int, Int)); body = (App ((Var "add"), (BoolLit true)))}
  
  [TYPECHECK ERROR] [bad] '[Type mismatch] Expected: 'Int', got: 'Bool''

Match arm type mismatch: one arm returns Int, the other Bool. Expect a mismatch, expected Int, 
got Bool.

  $ typ files/negative/match_arm_type_mismatch.lang
  Executing files/negative/match_arm_type_mismatch.lang...
  TypeDecl {name = "Option"; params = ["a"];
    variants = [("Some", [(TVar "a")]); ("None", [])]}
  
  FnDecl {name = "bad"; type_params = [];
    params = [("o", (TApp ("Option", [Int])))]; ret_ty = Int;
    body =
    (Match ((Var "o"),
       [((PCtor ("Some", [(PVar "x")])), (Var "x"));
         ((PCtor ("None", [])), (BoolLit true))]
       ))}
  
  [TYPECHECK ERROR] [bad] '[Type mismatch] Expected: 'Int', got: 'Bool''

Constructor pattern arity mismatch: Some with no argument. Expect Arity_mismatch, expected 1, 
got 0.

  $ typ files/negative/ctor_pat_arity_mismatch.lang
  Executing files/negative/ctor_pat_arity_mismatch.lang...
  TypeDecl {name = "Option"; params = ["a"];
    variants = [("Some", [(TVar "a")]); ("None", [])]}
  
  FnDecl {name = "bad"; type_params = [];
    params = [("o", (TApp ("Option", [Int])))]; ret_ty = Int;
    body =
    (Match ((Var "o"),
       [((PCtor ("Some", [])), (IntLit 1)); ((PCtor ("None", [])), (IntLit 0))]
       ))}
  
  [TYPECHECK ERROR] [bad] '[Arity_mismatch] Expected 1 args, got 0 args'


