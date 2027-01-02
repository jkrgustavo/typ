With no file or an explicit dash, typ reads standard input.

  $ echo 'fn main() -> Int = 40 + 2' | typ
  42
  $ echo 'fn main() -> Int = 40 + 2' | typ -
  42

Normal output contains just the value. Debug output goes to stderr.

  $ echo 'fn main() -> Int = 42' > answer.lang
  $ typ answer.lang
  42
  $ typ --debug answer.lang 2>trace
  42
  $ head -n 1 trace
  Executing answer.lang...
  $ grep -q 'fn main' trace

Help succeeds. Invalid arguments exit with status 2.

  $ typ --help >help
  $ head -n 1 help
  Usage: typ [--debug] [FILE | -]
  $ typ --unknown 2>/dev/null
  [2]
  $ typ answer.lang answer.lang 2>/dev/null
  [2]

Type errors go to stderr and exit with status 1.

  $ echo 'fn main() -> Int = true' | typ 2>errors
  Program failed!
  [1]
  $ grep -q 'Type mismatch' errors
