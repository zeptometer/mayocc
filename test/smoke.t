Compile expressions, assemble and run
  $ mayocc '5+20-4;' > tmp.s
  $ cc -o tmp tmp.s
  $ ./tmp
  [21]

  $ mayocc '42;' > tmp.s
  $ cc -o tmp tmp.s
  $ ./tmp
  [42]

  $ mayocc '2+11;' > tmp.s
  $ cc -o tmp tmp.s
  $ ./tmp
  [13]

  $ mayocc ' 12 + 34 - 5 ;' > tmp.s
  $ cc -o tmp tmp.s
  $ ./tmp
  [41]

  $ mayocc '5+6*7;' > tmp.s
  $ cc -o tmp tmp.s
  $ ./tmp
  [47]

  $ mayocc '5*(9-6);' > tmp.s
  $ cc -o tmp tmp.s
  $ ./tmp
  [15]

  $ mayocc '(3+5)/2;' > tmp.s
  $ cc -o tmp tmp.s
  $ ./tmp
  [4]

  $ mayocc '+5;' > tmp.s
  $ cc -o tmp tmp.s
  $ ./tmp
  [5]

  $ mayocc '- -5;' > tmp.s
  $ cc -o tmp tmp.s
  $ ./tmp
  [5]

  $ mayocc '--10;' > tmp.s
  $ cc -o tmp tmp.s
  $ ./tmp
  [10]

  $ mayocc '-5+10;' > tmp.s
  $ cc -o tmp tmp.s
  $ ./tmp
  [5]

  $ mayocc '- -3+4;' > tmp.s
  $ cc -o tmp tmp.s
  $ ./tmp
  [7]

  $ mayocc '0==1;' > tmp.s
  $ cc -o tmp tmp.s
  $ ./tmp

  $ mayocc '1==1;' > tmp.s
  $ cc -o tmp tmp.s
  $ ./tmp
  [1]

  $ mayocc '0!=1;' > tmp.s
  $ cc -o tmp tmp.s
  $ ./tmp
  [1]

  $ mayocc '1!=1;' > tmp.s
  $ cc -o tmp tmp.s
  $ ./tmp

  $ mayocc '0<1;' > tmp.s
  $ cc -o tmp tmp.s
  $ ./tmp
  [1]

  $ mayocc '1<0;' > tmp.s
  $ cc -o tmp tmp.s
  $ ./tmp

  $ mayocc '1<=1;' > tmp.s
  $ cc -o tmp tmp.s
  $ ./tmp
  [1]

  $ mayocc '1>0;' > tmp.s
  $ cc -o tmp tmp.s
  $ ./tmp
  [1]

  $ mayocc '1>=0;' > tmp.s
  $ cc -o tmp tmp.s
  $ ./tmp
  [1]

  $ mayocc '1>=2;' > tmp.s
  $ cc -o tmp tmp.s
  $ ./tmp

  $ mayocc '(1+2)*3 == 9;' > tmp.s
  $ cc -o tmp tmp.s
  $ ./tmp
  [1]

Variables
  $ mayocc 'a=3;' > tmp.s
  $ cc -o tmp tmp.s
  $ ./tmp
  [3]

  $ mayocc 'a=3; a;' > tmp.s
  $ cc -o tmp tmp.s
  $ ./tmp
  [3]

  $ mayocc 'a=3; b=4; a+b;' > tmp.s
  $ cc -o tmp tmp.s
  $ ./tmp
  [7]

  $ mayocc 'a=3; b=5*6-8; a+b/2;' > tmp.s
  $ cc -o tmp tmp.s
  $ ./tmp
  [14]

  $ mayocc 'a=b=2; a+b;' > tmp.s
  $ cc -o tmp tmp.s
  $ ./tmp
  [4]

Multi-char variables
  $ mayocc 'foo=3;' > tmp.s
  $ cc -o tmp tmp.s
  $ ./tmp
  [3]

  $ mayocc 'foo=3; foo;' > tmp.s
  $ cc -o tmp tmp.s
  $ ./tmp
  [3]

  $ mayocc 'foo=3; bar=4; foo+bar;' > tmp.s
  $ cc -o tmp tmp.s
  $ ./tmp
  [7]

Return
  $ mayocc 'return 5;' > tmp.s
  $ cc -o tmp tmp.s
  $ ./tmp
  [5]

  $ mayocc 'a=3; return a;' > tmp.s
  $ cc -o tmp tmp.s
  $ ./tmp
  [3]

  $ mayocc 'return 5; return 8;' > tmp.s
  $ cc -o tmp tmp.s
  $ ./tmp
  [5]

Control flow
  $ mayocc 'if (0) 1; else 2;' > tmp.s
  $ cc -o tmp tmp.s
  $ ./tmp
  [2]

  $ mayocc 'if (1) 2; else 3;' > tmp.s
  $ cc -o tmp tmp.s
  $ ./tmp
  [2]

  $ mayocc 'if (0) 1;' > tmp.s
  $ cc -o tmp tmp.s
  $ ./tmp

  $ mayocc 'a=0; while (a<3) a=a+1; a;' > tmp.s
  $ cc -o tmp tmp.s
  $ ./tmp
  [3]

Blocks
  $ mayocc '{ 1; 2; 3; }' > tmp.s
  $ cc -o tmp tmp.s
  $ ./tmp

  $ mayocc 'if (1) { a=2; a=a+3; } else { a=10; } a;' > tmp.s
  $ cc -o tmp tmp.s
  $ ./tmp
  [5]

  $ mayocc 'a=0; while (a<3) { a=a+1; } a;' > tmp.s
  $ cc -o tmp tmp.s
  $ ./tmp
  [3]

Function calls
  $ cat > foo.c <<'EOF'
  > int foo(int a, int b) { return a * 10 + b; }
  > EOF
  $ cc -c -o foo.o foo.c
  $ mayocc 'foo(20, 22);' > tmp.s
  $ cc -o tmp tmp.s foo.o
  $ ./tmp
  [222]

  $ mayocc '1+foo(20, 22);' > tmp.s
  $ cc -o tmp tmp.s foo.o
  $ ./tmp
  [223]

  $ mayocc 'for (i=0; i<3; i=i+1) 0; i;' > tmp.s
  $ cc -o tmp tmp.s
  $ ./tmp
  [3]

Error handling
  $ mayocc
  Usage: mayocc <expression>
  [1]

  $ mayocc '5+;'
  5+;
    ^ number expected
  [1]

  $ mayocc '5+!'
  5+!
    ^ unexpected character: '!'
  [1]
