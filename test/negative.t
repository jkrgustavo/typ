Each of these programs should be rejected by the type checker, with a nonzero exit code.

Too many args: add 1 2 3. Expect Not_a_function Int.

  $ typ files/negative/too_many_args.lang
  in fn 'bad':
  	[Not a function] Expected a function, found type 'Int'
  Program failed!
  [1]

Forgotten arg: add 1 where an Int is expected. Expect a mismatch, expected Int, got Int -> Int.

  $ typ files/negative/forgotten_arg.lang
  in fn 'bad':
  	[Type mismatch] Expected: 'Int', got: 'Int -> Int'
  Program failed!
  [1]

Wrong type in partial app: add true. Expect a mismatch, expected Int, got Bool.

  $ typ files/negative/wrong_typ_partial_app.lang
  in fn 'bad':
  	[Type mismatch] Expected: 'Int', got: 'Bool'
  Program failed!
  [1]

Match arm type mismatch: one arm returns Int, the other Bool. Expect a mismatch, expected Int, 
got Bool.

  $ typ files/negative/match_arm_type_mismatch.lang
  in fn 'bad':
  	[Type mismatch] Expected: 'Int', got: 'Bool'
  Program failed!
  [1]

Constructor pattern arity mismatch: Some with no argument. Expect Arity_mismatch, expected 1, 
got 0.

  $ typ files/negative/ctor_pat_arity_mismatch.lang
  in fn 'bad':
  	[Arity_mismatch] Expected 1 args, got 0 args
  Program failed!
  [1]

Undeclared type variable in a return type.
Expect undeclared type variable a, in fn 'f'.

  $ typ files/negative/undeclared_return_var.lang
  in fn 'f':
  	[Undeclared type var] Undeclared type var 'a'
  Program failed!
  [1]

Annotated let using itself.
Expect unbound variable x.

  $ typ files/negative/recursive_let.lang
  in fn 'main':
  in let 'x':
  	[Unbound variable] 'x'
  Program failed!
  [1]

Too many type arguments.
Expect an arity mismatch, expected 1, got 2.

  $ typ files/negative/type_arity.lang
  in fn 'f':
  in parameter 'o':
  	[Arity_mismatch] Expected 1 args, got 2 args
  Program failed!
  [1]

Undeclared type variable in a constructor.
Expect undeclared type variable t, in constructor 'B'.

  $ typ files/negative/undeclared_ctor_var.lang
  in type declaration 'Box':
  in constructor 'B':
  	[Undeclared type var] Undeclared type var 't'
  Program failed!
  [1]
