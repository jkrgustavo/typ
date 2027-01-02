Basic programs should finish successfully and print the expected value.
Keep the trace on failure. Each argument contributes one line of source.

  $ run() { printf '%s\n' "$@" > basics.lang || return 1; typ basics.lang > basics.log 2>&1 && tail -n 1 basics.log || { cat basics.log; return 1; }; }

A minimal entry point returns unit.

  $ run 'fn main() -> Unit = ()'
  ()

Comments end at the newline. Addition binds inside the selected branch.

  $ run 'fn main() -> Int = // choose the sum' '  if true then 40 + 2 else 0'
  42

The false branch is reachable too.

  $ run 'fn main() -> Bool = if false then false else true'
  true

The old binding is still visible on the right side of a shadowing let.

  $ run 'fn main() -> Int = let x = 5; let x = x + 1; x'
  6

A closure keeps the binding it captured, even after the name is reused.

  $ run 'fn main() -> Int = let x = 10; let f = fn() => x; let x = 20; f()'
  10

A block can shadow a name without changing its outer binding.

  $ run 'fn main() -> (Int, Int) = let x = 1; ({ let x = 2; x }, x)'
  (2, 1)

Record fields are selected by name even when the annotation reverses them.

  $ run 'fn main() -> Bool = let r: { a: Int, b: Bool } = { b: true, a: 3 }; r.b'
  true

A partial application can be called more than once.

  $ run 'fn add(x: Int, y: Int) -> Int = x + y' 'fn main() -> (Int, Int) = let inc = add(1); (inc(2), inc(9))'
  (3, 10)

A literal arm wins on a match. The fallback binds the original value.

  $ run 'fn bump(x: Int) -> Int = match x with | 0 => 9 | n => n + 1' 'fn main() -> (Int, Int) = (bump(0), bump(4))'
  (9, 5)

An escaped quote in a string pattern matches the same character in a literal.

  $ run 'fn main() -> Bool = match "a\"b" with | "a\"b" => true | _ => false'
  true

One generic function can be instantiated at two different types.

  $ run 'fn id<a>(x: a) -> a = x' 'fn main() -> (String, Float) = (id("ok"), id(1.5))'
  ("ok", 1.5)

A forward reference works at runtime. The second call to start terminates the recursion.

  $ run 'fn start(b: Bool) -> Int = if b then 7 else next()' 'fn next() -> Int = start(true)' 'fn main() -> Int = start(false)'
  7
