let () =
  Test_unify.run ();
  Test_diag.run ();
  Test_syntax.run ();
  Test_typecheck.run ();
  Test_exhaust.run ();
  Test_eval.run ();
  Test_support.finish ()
