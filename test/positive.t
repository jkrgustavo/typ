Uses tuples with both values and expressions, as arguments to functions, and for pattern
matching. Should typecheck, parse, and evaluate to (35, 5, 21, 1).

  $ typ files/tuples.lang
  Executing files/tuples.lang...
  > type Option<a>
    | Some((TVar "a"))
    | None()
  
  > fn add_one(x: Int) -> (Int)
    > add
      > var x
        => Int
      > (IntLit 1)
        => Int
      => Int
  > fn apply(f: a -> b, x: a) -> (b)
    > app
      > var f
        => a -> b
      > var x
        => a
      => b
  > fn demo(flag: Bool, opt: Option<Int>) -> (Int)
    > let pt
      > record
        > (IntLit 10)
          => Int
        > (IntLit 20)
          => Int
        => { x: Int, y: Int }
      > let inc
        > fn n
          > add
            > var n
              => ?t0
            > .x
              > var pt
                => { x: Int, y: Int }
              => Int
            => Int
          => Int -> Int
        > let pair
          > tuple
            > .y
              > var pt
                => { x: Int, y: Int }
              => Int
            > var flag
              => Bool
            => (Int, Bool)
          > let bonus
            > match
              > var pair
                => (Int, Bool)
              > var y
                => Int
              > (IntLit 0)
                => Int
              => Int
            > match
              > tuple
                > var opt
                  => Option<Int>
                > var flag
                  => Bool
                => (Option<Int>, Bool)
              > add
                > app
                  > app
                    > var apply
                      => (?t10 -> ?t11) -> ?t10 -> ?t11
                    > var inc
                      => Int -> Int
                    => Int -> Int
                  > var v
                    => Int
                  => Int
                > var bonus
                  => Int
                => Int
              > let base
                > (IntLit 0)
                  => Int
                > add
                  > var base
                    => Int
                  > var v
                    => Int
                  => Int
                => Int
              > app
                > var add_one
                  => Int -> Int
                > var bonus
                  => Int
                => Int
              => Int
            => Int
          => Int
        => Int
      => Int
  > fn main(_: Unit) -> ((Int, Int, Int, Int))
    > let one
      > app
        > app
          > var demo
            => Bool -> Option<Int> -> Int
          > (BoolLit true)
            => Bool
          => Option<Int> -> Int
        > app
          > ctor Some
            => ?t1 -> Option<?t1>
          > (IntLit 5)
            => Int
          => Option<Int>
        => Int
      > let two
        > app
          > app
            > var demo
              => Bool -> Option<Int> -> Int
            > (BoolLit false)
              => Bool
            => Option<Int> -> Int
          > app
            > ctor Some
              => ?t5 -> Option<?t5>
            > (IntLit 5)
              => Int
            => Option<Int>
          => Int
        > let three
          > app
            > app
              > var demo
                => Bool -> Option<Int> -> Int
              > (BoolLit true)
                => Bool
              => Option<Int> -> Int
            > ctor None
              => Option<?t9>
            => Int
          > let four
            > app
              > app
                > var demo
                  => Bool -> Option<Int> -> Int
                > (BoolLit false)
                  => Bool
                => Option<Int> -> Int
              > ctor None
                => Option<?t12>
              => Int
            > tuple
              > var one
                => Int
              > var two
                => Int
              > var three
                => Int
              > var four
                => Int
              => (Int, Int, Int, Int)
            => (Int, Int, Int, Int)
          => (Int, Int, Int, Int)
        => (Int, Int, Int, Int)
      => (Int, Int, Int, Int)
  (35, 5, 21, 1)

The big one. Type decls, generics, currying, partial app, mutual recursion, records, lambdas,
and match should all typecheck. Running it should eval to Some(Pair(true, 47)).

  $ typ files/positive.lang
  Executing files/positive.lang...
  > type Option<a>
    | Some((TVar "a"))
    | None()
  
  > type Pair<a, b>
    | Pair((TVar "a"), (TVar "b"))
  
  > fn id(x: a) -> (a)
    > var x
      => a
  > fn add(x: Int, y: Int) -> (Int)
    > add
      > var x
        => Int
      > var y
        => Int
      => Int
  > fn apply(f: a -> b, x: a) -> (b)
    > app
      > var f
        => a -> b
      > var x
        => a
      => b
  > fn map_option(f: a -> b, opt: Option<a>) -> (Option<b>)
    > match
      > var opt
        => Option<a>
      > app
        > ctor Some
          => ?t2 -> Option<?t2>
        > app
          > var f
            => a -> b
          > var x
            => a
          => b
        => Option<b>
      > ctor None
        => Option<?t6>
      => Option<b>
  > fn start(flag: Bool, n: Int) -> (Int)
    > if
      > var flag
        => Bool
      > var n
        => Int
      > app
        > var helper
          => Int -> Int
        > add
          > var n
            => Int
          > (IntLit 1)
            => Int
          => Int
        => Int
      => Int
  > fn helper(n: Int) -> (Int)
    > app
      > app
        > var start
          => Bool -> Int -> Int
        > (BoolLit true)
          => Bool
        => Int -> Int
      > var n
        => Int
      => Int
  > fn main(_: Unit) -> (Option<Pair<Bool, Int>>)
    > let pt
      > record
        > app
          > var id
            => ?t0 -> ?t0
          > (IntLit 10)
            => Int
          => Int
        > app
          > var id
            => ?t2 -> ?t2
          > (IntLit 20)
            => Int
          => Int
        => { x: Int, y: Int }
      > let add10
        > app
          > var add
            => Int -> Int -> Int
          > (IntLit 10)
            => Int
          => Int -> Int
        > let add5
          > app
            > var add
              => Int -> Int -> Int
            > (IntLit 5)
              => Int
            => Int -> Int
          > let sum
            > app
              > app
                > var add
                  => Int -> Int -> Int
                > app
                  > var add10
                    => Int -> Int
                  > .x
                    > var pt
                      => { x: Int, y: Int }
                    => Int
                  => Int
                => Int -> Int
              > app
                > var add5
                  => Int -> Int
                > .y
                  > var pt
                    => { x: Int, y: Int }
                  => Int
                => Int
              => Int
            > let inc
              > fn x
                > add
                  > var x
                    => ?t10
                  > (IntLit 1)
                    => Int
                  => Int
                => Int -> Int
              > let pair_sum
                > fn x
                  > fn y
                    > add
                      > var x
                        => ?t11
                      > var y
                        => ?t12
                      => Int
                    => Int -> Int
                  => Int -> Int -> Int
                > let thunk
                  > fn _
                    > app
                      > app
                        > var pair_sum
                          => Int -> Int -> Int
                        > var sum
                          => Int
                        => Int -> Int
                      > app
                        > var inc
                          => Int -> Int
                        > (IntLit 1)
                          => Int
                        => Int
                      => Int
                    => Unit -> Int
                  > let opt_val
                    > app
                      > app
                        > var apply
                          => (?t16 -> ?t17) -> ?t16 -> ?t17
                        > ctor Some
                          => ?t18 -> Option<?t18>
                        => ?t18 -> Option<?t18>
                      > app
                        > var thunk
                          => Unit -> Int
                        > UnitLit
                          => Unit
                        => Int
                      => Option<Int>
                    > let make_true_pair
                      > app
                        > ctor Pair
                          => ?t22 -> ?t23 -> Pair<?t22, ?t23>
                        > (BoolLit true)
                          => Bool
                        => ?t23 -> Pair<Bool, ?t23>
                      > let tag_opt
                        > app
                          > var map_option
                            => (?t25 -> ?t26) -> Option<?t25> -> Option<?t26>
                          > var make_true_pair
                            => ?t23 -> Pair<Bool, ?t23>
                          => Option<?t23> -> Option<Pair<Bool, ?t23>>
                        > app
                          > var tag_opt
                            => Option<?t23> -> Option<Pair<Bool, ?t23>>
                          > var opt_val
                            => Option<Int>
                          => Option<Pair<Bool, Int>>
                        => Option<Pair<Bool, Int>>
                      => Option<Pair<Bool, Int>>
                    => Option<Pair<Bool, Int>>
                  => Option<Pair<Bool, Int>>
                => Option<Pair<Bool, Int>>
              => Option<Pair<Bool, Int>>
            => Option<Pair<Bool, Int>>
          => Option<Pair<Bool, Int>>
        => Option<Pair<Bool, Int>>
      => Option<Pair<Bool, Int>>
  Some(Pair(true, 47))
