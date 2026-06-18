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

  $ mayocc '5+6*7' > tmp.s
  $ cc -o tmp tmp.s
  $ ./tmp
  [47]

  $ mayocc '5*(9-6)' > tmp.s
  $ cc -o tmp tmp.s
  $ ./tmp
  [15]

  $ mayocc '(3+5)/2' > tmp.s
  $ cc -o tmp tmp.s
  $ ./tmp
  [4]

  $ mayocc '+5' > tmp.s
  $ cc -o tmp tmp.s
  $ ./tmp
  [5]

  $ mayocc '- -5' > tmp.s
  $ cc -o tmp tmp.s
  $ ./tmp
  [5]

  $ mayocc '--10' > tmp.s
  $ cc -o tmp tmp.s
  $ ./tmp
  [10]

  $ mayocc '-5+10' > tmp.s
  $ cc -o tmp tmp.s
  $ ./tmp
  [5]

  $ mayocc '- -3+4' > tmp.s
  $ cc -o tmp tmp.s
  $ ./tmp
  [7]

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
