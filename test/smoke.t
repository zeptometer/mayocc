Compile a number, assemble and run
  $ mayocc 42 > tmp.s
  $ cc -o tmp tmp.s
  $ ./tmp
  [42]

  $ mayocc 0 > tmp.s
  $ cc -o tmp tmp.s
  $ ./tmp

  $ mayocc -5 > tmp.s
  $ cc -o tmp tmp.s
  $ ./tmp
  [251]

Error handling
  $ mayocc
  Usage: mayocc <number>
  [1]

  $ mayocc abc
  Error: invalid number
  [1]
