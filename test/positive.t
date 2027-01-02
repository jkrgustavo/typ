Uses tuples with both values and expressions, as arguments to functions, and for pattern
matching. Should typecheck, parse, and evaluate to (35, 5, 21, 1).

  $ typ files/tuples.lang
  (35, 5, 21, 1)

The big one. Type decls, generics, currying, partial app, mutual recursion, records, lambdas,
and match should all typecheck. Running it should eval to Some(Pair(true, 47)).

  $ typ files/positive.lang
  Some(Pair(true, 47))
