Each of these programs should be rejected by the type checker, with a nonzero exit code.

Too many args: add 1 2 3. Expect Not_a_function Int.

  $ typ files/negative/too_many_args.lang
  Executing files/negative/too_many_args.lang...
  > fn add(x: Int, y: Int) -> (Int)
    > add
      > var x
        => Int
      > var y
        => Int
      => Int
  > fn bad(_: Unit) -> (Int)
    > app
      > app
        > app
          > var add
            => Int -> Int -> Int
          > (IntLit 1)
            => Int
          => Int -> Int
        > (IntLit 2)
          => Int
        => Int
      > (IntLit 3)
        => Int
      => TError
  in fn 'bad':
  	[Not a function] Expected a function, found type 'Int'
  Program failed!

Forgotten arg: add 1 where an Int is expected. Expect a mismatch, expected Int, got Int -> Int.

  $ typ files/negative/forgotten_arg.lang
  Executing files/negative/forgotten_arg.lang...
  > fn add(x: Int, y: Int) -> (Int)
    > add
      > var x
        => Int
      > var y
        => Int
      => Int
  > fn bad(_: Unit) -> (Int)
    > app
      > var add
        => Int -> Int -> Int
      > (IntLit 1)
        => Int
      => Int -> Int
  in fn 'bad':
  	[Type mismatch] Expected: 'Int', got: 'Int -> Int'
  Program failed!

Wrong type in partial app: add true. Expect a mismatch, expected Int, got Bool.

  $ typ files/negative/wrong_typ_partial_app.lang
  Executing files/negative/wrong_typ_partial_app.lang...
  > fn add(x: Int, y: Int) -> (Int)
    > add
      > var x
        => Int
      > var y
        => Int
      => Int
  > fn bad(_: Unit) -> (Int -> Int)
    > app
      > var add
        => Int -> Int -> Int
      > (BoolLit true)
        => Bool
      => Int -> Int
  in fn 'bad':
  	[Type mismatch] Expected: 'Int', got: 'Bool'
  Program failed!

Match arm type mismatch: one arm returns Int, the other Bool. Expect a mismatch, expected Int, 
got Bool.

  $ typ files/negative/match_arm_type_mismatch.lang
  Executing files/negative/match_arm_type_mismatch.lang...
  > type Option<a>
    | Some((TVar "a"))
    | None()
  
  > fn bad(o: Option<Int>) -> (Int)
    > match
      > var o
        => Option<Int>
      > var x
        => Int
      > (BoolLit true)
        => Bool
      => Int
  in fn 'bad':
  	[Type mismatch] Expected: 'Int', got: 'Bool'
  Program failed!

Constructor pattern arity mismatch: Some with no argument. Expect Arity_mismatch, expected 1, 
got 0.

  $ typ files/negative/ctor_pat_arity_mismatch.lang
  Executing files/negative/ctor_pat_arity_mismatch.lang...
  > type Option<a>
    | Some((TVar "a"))
    | None()
  
  > fn bad(o: Option<Int>) -> (Int)
    > match
      > var o
        => Option<Int>
      > (IntLit 1)
        => Int
      > (IntLit 0)
        => Int
      => Int
  in fn 'bad':
  	[Arity_mismatch] Expected 1 args, got 0 args
  Program failed!

Undeclared type variable in a return type.
Expect undeclared type variable a, in fn 'f'.

  $ typ files/negative/undeclared_return_var.lang
  Executing files/negative/undeclared_return_var.lang...
  > fn f(_: Unit) -> (a)
    > (IntLit 5)
      => Int
  > fn main(_: Unit) -> (String)
    > app
      > var f
        => Unit -> a
      > UnitLit
        => Unit
      => ?t0
  in fn 'f':
  	[Undeclared type var] Undeclared type var 'a'
  Program failed!

Annotated let using itself.
Expect unbound variable x.

  $ typ files/negative/recursive_let.lang
  Executing files/negative/recursive_let.lang...
  > fn main(_: Unit) -> (Int)
    > let x
      > add
        > var x
          => TError
        > (IntLit 1)
          => Int
        => Int
      > var x
        => Int
      => Int
  in fn 'main':
  in let 'x':
  	[Unbound variable] 'x'
  Program failed!

Too many type arguments.
Expect an arity mismatch, expected 1, got 2.

  $ typ files/negative/type_arity.lang
  Executing files/negative/type_arity.lang...
  > type Opt<a>
    | None()
    | Some((TVar "a"))
  
  > fn f(o: Opt<Int, Int>) -> (Int)
    > (IntLit 1)
      => Int
  > fn main(_: Unit) -> (Int)
    > (IntLit 1)
      => Int
  in fn 'f':
  in parameter 'o':
  	[Arity_mismatch] Expected 1 args, got 2 args
  Program failed!

Undeclared type variable in a constructor.
Expect undeclared type variable t, in constructor 'B'.

  $ typ files/negative/undeclared_ctor_var.lang
  Executing files/negative/undeclared_ctor_var.lang...
  > type Box<>
    | B((TVar "t"))
  
  > fn main(_: Unit) -> (Int)
    > (IntLit 1)
      => Int
  in type declaration 'Box':
  in constructor 'B':
  	[Undeclared type var] Undeclared type var 't'
  Program failed!
