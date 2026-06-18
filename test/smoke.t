Compile expressions, assemble and run
  $ mayocc '5+20-4' > tmp.s
  $ cc -o tmp tmp.s
  $ ./tmp
  [21]

  $ mayocc 42 > tmp.s
  $ cc -o tmp tmp.s
  $ ./tmp
  [42]

  $ mayocc '2+11' > tmp.s
  $ cc -o tmp tmp.s
  $ ./tmp
  [13]

  $ mayocc ' 12 + 34 - 5 ' > tmp.s
  $ cc -o tmp tmp.s
  $ ./tmp
  [41]

Error handling
  $ mayocc
  Usage: mayocc <expression>
  [1]

  $ mayocc '5+'
  5+
    ^ number expected
  [1]

  $ mayocc '5+abc'
  5+abc
    ^ unexpected character: 'a'
  [1]
