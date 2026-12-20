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
  in fn 'bad': [Not a function] Expected a function, found type 'Int'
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
  in fn 'bad': [Type mismatch] Expected: 'Int', got: 'Int -> Int'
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
  in fn 'bad': [Type mismatch] Expected: 'Int', got: 'Bool'
  Program failed!

Match arm type mismatch: one arm returns Int, the other Bool. Expect a mismatch, expected Int, 
got Bool.

  $ typ files/negative/match_arm_type_mismatch.lang
  Executing files/negative/match_arm_type_mismatch.lang...
  > type Option<a>
    | Some(a)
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
  in fn 'bad': [Type mismatch] Expected: 'Int', got: 'Bool'
  Program failed!

Constructor pattern arity mismatch: Some with no argument. Expect Arity_mismatch, expected 1, 
got 0.

  $ typ files/negative/ctor_pat_arity_mismatch.lang
  Executing files/negative/ctor_pat_arity_mismatch.lang...
  > type Option<a>
    | Some(a)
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
  in fn 'bad': [Arity_mismatch] Expected 1 args, got 0 args
  Program failed!


