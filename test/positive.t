The big one. Type decls, generics, currying, partial app, mutual recursion, records, lambdas,
and match should all typecheck. Running it should eval to Some(Pair(true, 47)).

  $ typ files/positive.lang
  Executing files/positive.lang...
  TypeDecl {name = "Option"; params = ["a"];
    variants = [("Some", [(TVar "a")]); ("None", [])]}
  
  TypeDecl {name = "Pair"; params = ["a"; "b"];
    variants = [("Pair", [(TVar "a"); (TVar "b")])]}
  
  FnDecl {name = "id"; type_params = ["a"]; params = [("x", (TVar "a"))];
    ret_ty = (TVar "a"); body = (Var "x")}
  
  FnDecl {name = "add"; type_params = []; params = [("x", Int); ("y", Int)];
    ret_ty = Int; body = (Add ((Var "x"), (Var "y")))}
  
  FnDecl {name = "apply"; type_params = ["a"; "b"];
    params = [("f", (Arrow ((TVar "a"), (TVar "b")))); ("x", (TVar "a"))];
    ret_ty = (TVar "b"); body = (App ((Var "f"), (Var "x")))}
  
  FnDecl {name = "map_option"; type_params = ["a"; "b"];
    params =
    [("f", (Arrow ((TVar "a"), (TVar "b"))));
      ("opt", (TApp ("Option", [(TVar "a")])))];
    ret_ty = (TApp ("Option", [(TVar "b")]));
    body =
    (Match ((Var "opt"),
       [((PCtor ("Some", [(PVar "x")])),
         (App ((Ctor "Some"), (App ((Var "f"), (Var "x"))))));
         ((PCtor ("None", [])), (Ctor "None"))]
       ))}
  
  FnDecl {name = "start"; type_params = [];
    params = [("flag", Bool); ("n", Int)]; ret_ty = Int;
    body =
    (If ((Var "flag"), (Var "n"),
       (App ((Var "helper"), (Add ((Var "n"), (IntLit 1)))))))}
  
  FnDecl {name = "helper"; type_params = []; params = [("n", Int)];
    ret_ty = Int;
    body = (App ((App ((Var "start"), (BoolLit true))), (Var "n")))}
  
  FnDecl {name = "main"; type_params = []; params = [("_", Unit)];
    ret_ty = (TApp ("Option", [(TApp ("Pair", [Bool; Int]))]));
    body =
    (Let ("pt",
       (RecordLit
          [("x", (App ((Var "id"), (IntLit 10))));
            ("y", (App ((Var "id"), (IntLit 20))))]),
       (Let ("add10", (App ((Var "add"), (IntLit 10))),
          (Let ("add5", (App ((Var "add"), (IntLit 5))),
             (Let ("sum",
                (App (
                   (App ((Var "add"),
                      (App ((Var "add10"), (Field ((Var "pt"), "x")))))),
                   (App ((Var "add5"), (Field ((Var "pt"), "y")))))),
                (Let ("inc", (Fun ("x", None, (Add ((Var "x"), (IntLit 1))))),
                   (Let ("pair_sum",
                      (Fun ("x", None,
                         (Fun ("y", None, (Add ((Var "x"), (Var "y"))))))),
                      (Let ("thunk",
                         (Fun ("_", (Some Unit),
                            (App ((App ((Var "pair_sum"), (Var "sum"))),
                               (App ((Var "inc"), (IntLit 1)))))
                            )),
                         (Let ("opt_val",
                            (App ((App ((Var "apply"), (Ctor "Some"))),
                               (App ((Var "thunk"), UnitLit)))),
                            (Let ("make_true_pair",
                               (App ((Ctor "Pair"), (BoolLit true))),
                               (Let ("tag_opt",
                                  (App ((Var "map_option"),
                                     (Var "make_true_pair"))),
                                  (App ((Var "tag_opt"), (Var "opt_val")))))
                               ))
                            ))
                         ))
                      ))
                   ))
                ))
             ))
          ))
       ))}
  
  [add]
  { vars = []; ty = (Arrow (Int, (Arrow (Int, Int)))) }
  
  [apply]
  { vars = ["a"; "b"];
    ty =
    (Arrow ((Arrow ((TVar "a"), (TVar "b"))), (Arrow ((TVar "a"), (TVar "b")))
       ))
    }
  
  [helper]
  { vars = []; ty = (Arrow (Int, Int)) }
  
  [id]
  { vars = ["a"]; ty = (Arrow ((TVar "a"), (TVar "a"))) }
  
  [main]
  { vars = [];
    ty = (Arrow (Unit, (TApp ("Option", [(TApp ("Pair", [Bool; Int]))])))) }
  
  [map_option]
  { vars = ["a"; "b"];
    ty =
    (Arrow ((Arrow ((TVar "a"), (TVar "b"))),
       (Arrow ((TApp ("Option", [(TVar "a")])), (TApp ("Option", [(TVar "b")]))
          ))
       ))
    }
  
  [start]
  { vars = []; ty = (Arrow (Bool, (Arrow (Int, Int)))) }
  
  Some(Pair(true, 47))
