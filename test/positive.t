The big one. Type decls, generics, currying, partial app, mutual recursion, records, lambdas,
and match should all typecheck. Running it should eval to Some(Pair(true, 47)).

  $ typ files/positive.lang
  Executing files/positive.lang...
  > type Option<a>
    | Some(a)
    | None()
  
  > type Pair<a, b>
    | Pair(a, b)
  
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
