Compile expressions, assemble and run
  $ mayocc 'int main() { 5+20-4; }' > tmp.s
  $ cc -o tmp tmp.s
  $ ./tmp
  [21]

  $ mayocc 'int main() { 42; }' > tmp.s
  $ cc -o tmp tmp.s
  $ ./tmp
  [42]

  $ mayocc 'int main() { 2+11; }' > tmp.s
  $ cc -o tmp tmp.s
  $ ./tmp
  [13]

  $ mayocc 'int main() { 12 + 34 - 5 ; }' > tmp.s
  $ cc -o tmp tmp.s
  $ ./tmp
  [41]

  $ mayocc 'int main() { 5+6*7; }' > tmp.s
  $ cc -o tmp tmp.s
  $ ./tmp
  [47]

  $ mayocc 'int main() { 5*(9-6); }' > tmp.s
  $ cc -o tmp tmp.s
  $ ./tmp
  [15]

  $ mayocc 'int main() { (3+5)/2; }' > tmp.s
  $ cc -o tmp tmp.s
  $ ./tmp
  [4]

  $ mayocc 'int main() { +5; }' > tmp.s
  $ cc -o tmp tmp.s
  $ ./tmp
  [5]

  $ mayocc 'int main() { - -5; }' > tmp.s
  $ cc -o tmp tmp.s
  $ ./tmp
  [5]

  $ mayocc 'int main() { --10; }' > tmp.s
  $ cc -o tmp tmp.s
  $ ./tmp
  [10]

  $ mayocc 'int main() { -5+10; }' > tmp.s
  $ cc -o tmp tmp.s
  $ ./tmp
  [5]

  $ mayocc 'int main() { - -3+4; }' > tmp.s
  $ cc -o tmp tmp.s
  $ ./tmp
  [7]

  $ mayocc 'int main() { 0==1; }' > tmp.s
  $ cc -o tmp tmp.s
  $ ./tmp

  $ mayocc 'int main() { 1==1; }' > tmp.s
  $ cc -o tmp tmp.s
  $ ./tmp
  [1]

  $ mayocc 'int main() { 0!=1; }' > tmp.s
  $ cc -o tmp tmp.s
  $ ./tmp
  [1]

  $ mayocc 'int main() { 1!=1; }' > tmp.s
  $ cc -o tmp tmp.s
  $ ./tmp

  $ mayocc 'int main() { 0<1; }' > tmp.s
  $ cc -o tmp tmp.s
  $ ./tmp
  [1]

  $ mayocc 'int main() { 1<0; }' > tmp.s
  $ cc -o tmp tmp.s
  $ ./tmp

  $ mayocc 'int main() { 1<=1; }' > tmp.s
  $ cc -o tmp tmp.s
  $ ./tmp
  [1]

  $ mayocc 'int main() { 1>0; }' > tmp.s
  $ cc -o tmp tmp.s
  $ ./tmp
  [1]

  $ mayocc 'int main() { 1>=0; }' > tmp.s
  $ cc -o tmp tmp.s
  $ ./tmp
  [1]

  $ mayocc 'int main() { 1>=2; }' > tmp.s
  $ cc -o tmp tmp.s
  $ ./tmp

  $ mayocc 'int main() { (1+2)*3 == 9; }' > tmp.s
  $ cc -o tmp tmp.s
  $ ./tmp
  [1]

Variables
  $ mayocc 'int main() { int a; a=3; }' > tmp.s
  $ cc -o tmp tmp.s
  $ ./tmp
  [3]

  $ mayocc 'int main() { int a; a=3; a; }' > tmp.s
  $ cc -o tmp tmp.s
  $ ./tmp
  [3]

  $ mayocc 'int main() { int a; int b; a=3; b=4; a+b; }' > tmp.s
  $ cc -o tmp tmp.s
  $ ./tmp
  [7]

  $ mayocc 'int main() { int a; int b; a=3; b=5*6-8; a+b/2; }' > tmp.s
  $ cc -o tmp tmp.s
  $ ./tmp
  [14]

  $ mayocc 'int main() { int a; int b; a=b=2; a+b; }' > tmp.s
  $ cc -o tmp tmp.s
  $ ./tmp
  [4]

Multi-char variables
  $ mayocc 'int main() { int foo; foo=3; }' > tmp.s
  $ cc -o tmp tmp.s
  $ ./tmp
  [3]

  $ mayocc 'int main() { int foo; foo=3; foo; }' > tmp.s
  $ cc -o tmp tmp.s
  $ ./tmp
  [3]

  $ mayocc 'int main() { int foo; int bar; foo=3; bar=4; foo+bar; }' > tmp.s
  $ cc -o tmp tmp.s
  $ ./tmp
  [7]

Return
  $ mayocc 'int main() { return 5; }' > tmp.s
  $ cc -o tmp tmp.s
  $ ./tmp
  [5]

  $ mayocc 'int main() { int a; a=3; return a; }' > tmp.s
  $ cc -o tmp tmp.s
  $ ./tmp
  [3]

  $ mayocc 'int main() { return 5; return 8; }' > tmp.s
  $ cc -o tmp tmp.s
  $ ./tmp
  [5]

Control flow
  $ mayocc 'int main() { if (0) 1; else 2; }' > tmp.s
  $ cc -o tmp tmp.s
  $ ./tmp
  [2]

  $ mayocc 'int main() { if (1) 2; else 3; }' > tmp.s
  $ cc -o tmp tmp.s
  $ ./tmp
  [2]

  $ mayocc 'int main() { if (0) 1; }' > tmp.s
  $ cc -o tmp tmp.s
  $ ./tmp

  $ mayocc 'int main() { int a; a=0; while (a<3) a=a+1; a; }' > tmp.s
  $ cc -o tmp tmp.s
  $ ./tmp
  [3]

Blocks
  $ mayocc 'int main() { { 1; 2; 3; } }' > tmp.s
  $ cc -o tmp tmp.s
  $ ./tmp

  $ mayocc 'int main() { int a; if (1) { a=2; a=a+3; } else { a=10; } a; }' > tmp.s
  $ cc -o tmp tmp.s
  $ ./tmp
  [5]

  $ mayocc 'int main() { int a; a=0; while (a<3) { a=a+1; } a; }' > tmp.s
  $ cc -o tmp tmp.s
  $ ./tmp
  [3]

Function calls
  $ cat > foo.c <<'EOF'
  > int foo(int a, int b) { return a * 10 + b; }
  > EOF
  $ cc -c -o foo.o foo.c
  $ mayocc 'int main() { foo(20, 22); }' > tmp.s
  $ cc -o tmp tmp.s foo.o
  $ ./tmp
  [222]

  $ mayocc 'int main() { 1+foo(20, 22); }' > tmp.s
  $ cc -o tmp tmp.s foo.o
  $ ./tmp
  [223]

Function definitions
  $ mayocc 'int add(int a, int b) { return a + b; } int main() { return add(3, 4); }' > tmp.s
  $ cc -o tmp tmp.s
  $ ./tmp
  [7]

  $ mayocc 'int fib(int n) { if (n <= 1) return n; return fib(n-1) + fib(n-2); } int main() { return fib(8); }' > tmp.s
  $ cc -o tmp tmp.s
  $ ./tmp
  [21]

Pointers
  $ mayocc 'int main() { int a; a=3; return *&a; }' > tmp.s
  $ cc -o tmp tmp.s
  $ ./tmp
  [3]

  $ mayocc 'int main() { int a; int *p; a=3; p=&a; *p=5; return a; }' > tmp.s
  $ cc -o tmp tmp.s
  $ ./tmp
  [5]

  $ mayocc 'int main() { int a; int *p; int **pp; a=3; p=&a; pp=&p; return **pp; }' > tmp.s
  $ cc -o tmp tmp.s
  $ ./tmp
  [3]

  $ mayocc 'int *identity(int *p) { return p; } int main() { int x; int *p; x=42; p=identity(&x); return *p; }' > tmp.s
  $ cc -o tmp tmp.s
  $ ./tmp
  [42]

Sizeof
  $ # sizeof an integer expression is 4 bytes.
  $ mayocc 'int main() { return sizeof(1); }' > tmp.s
  $ cc -o tmp tmp.s
  $ ./tmp
  [4]

  $ # sizeof may be written without parentheses because it is a unary operator.
  $ mayocc 'int main() { return sizeof 1; }' > tmp.s
  $ cc -o tmp tmp.s
  $ ./tmp
  [4]

  $ # sizeof a pointer expression is 8 bytes.
  $ mayocc 'int main() { int *p; return sizeof(p); }' > tmp.s
  $ cc -o tmp tmp.s
  $ ./tmp
  [8]

  $ # sizeof dereferences the type without evaluating the operand.
  $ mayocc 'int main() { int *p; return sizeof(*p); }' > tmp.s
  $ cc -o tmp tmp.s
  $ ./tmp
  [4]

  $ # sizeof uses the type of the complete expression.
  $ mayocc 'int main() { int *p; return sizeof(p+1); }' > tmp.s
  $ cc -o tmp tmp.s
  $ ./tmp
  [8]

  $ # The operand of sizeof is not evaluated at runtime.
  $ mayocc 'int main() { int x; x=7; return sizeof(x=3)+x; }' > tmp.s
  $ cc -o tmp tmp.s
  $ ./tmp
  [11]

  $ # sizeof itself has int type.
  $ mayocc 'int main() { return sizeof(sizeof(1)); }' > tmp.s
  $ cc -o tmp tmp.s
  $ ./tmp
  [4]

Arrays
  $ # An array reserves space for all of its elements and decays to a pointer.
  $ mayocc 'int main() { int a[2]; int *p; p=a; *p=42; return *p; }' > tmp.s
  $ cc -o tmp tmp.s
  $ ./tmp
  [42]

  $ # sizeof an int array includes the storage for every element.
  $ mayocc 'int main() { int a[3]; return sizeof(a); }' > tmp.s
  $ cc -o tmp tmp.s
  $ ./tmp
  [12]

  $ # Multidimensional arrays multiply the sizes of all dimensions.
  $ mayocc 'int main() { int a[2][3]; return sizeof(a); }' > tmp.s
  $ cc -o tmp tmp.s
  $ ./tmp
  [24]

  $ # Taking an array address produces a pointer-sized value.
  $ mayocc 'int main() { int a[3]; return sizeof(&a); }' > tmp.s
  $ cc -o tmp tmp.s
  $ ./tmp
  [8]

  $ # Direct array subscripting is lowered to pointer addition followed by dereference.
  $ mayocc 'int main() { int a[2]; a[1]=42; return a[1]; }' > tmp.s
  $ cc -o tmp tmp.s
  $ ./tmp
  [42]

  $ # Subscripting accepts an arbitrary integer expression as its index.
  $ mayocc 'int main() { int a[3]; int *p; p=a; p[1+1]=42; return *(p+2); }' > tmp.s
  $ cc -o tmp tmp.s
  $ ./tmp
  [42]

Pointer arithmetic
  $ # Adding one to an int* advances by sizeof(int), which is 4 bytes.
  $ mayocc 'int main() { int a; int b; int *p; a=3; b=5; p=&b; p=p+1; return *p; }' > tmp.s
  $ cc -o tmp tmp.s
  $ ./tmp
  [3]

  $ # Subtracting one from an int* moves back by sizeof(int), which is 4 bytes.
  $ mayocc 'int main() { int a; int b; int *p; a=3; b=5; p=&a; p=p-1; return *p; }' > tmp.s
  $ cc -o tmp tmp.s
  $ ./tmp
  [5]

  $ # Integer-plus-pointer addition also scales the integer by sizeof(int).
  $ mayocc 'int main() { int a; int b; int *p; a=3; b=5; p=&b; p=1+p; return *p; }' > tmp.s
  $ cc -o tmp tmp.s
  $ ./tmp
  [3]

  $ # Subtracting two int* values returns their distance in int-sized elements.
  $ mayocc 'int main() { int a; int b; int *p; int *q; p=&a; q=&b; return p-q; }' > tmp.s
  $ cc -o tmp tmp.s
  $ ./tmp
  [1]

  $ # Subtracting int** values divides the byte distance by sizeof(int*), 8.
  $ mayocc 'int main() { int *p; int *q; return (&p)-(&q); }' > tmp.s
  $ cc -o tmp tmp.s
  $ ./tmp
  [1]

  $ # Adding one to an int** advances by sizeof(int*), which is 8 bytes.
  $ mayocc 'int main() { int a; int b; int *p; int *q; int **pp; a=3; b=5; p=&a; q=&b; pp=&q; return **(pp+1); }' > tmp.s
  $ cc -o tmp tmp.s
  $ ./tmp
  [3]

  $ mayocc 'int main() { int i; for (i=0; i<3; i=i+1) 0; i; }' > tmp.s
  $ cc -o tmp tmp.s
  $ ./tmp
  [3]

Error handling
  $ mayocc
  Usage: mayocc <expression>
  [1]

  $ mayocc 'int main() { 5+; }'
  int main() { 5+; }
                 ^ number expected
  [1]

  $ mayocc 'int main() { 5+!; }'
  int main() { 5+!; }
                 ^ unexpected character: '!'
  [1]

Global variables
  $ mayocc 'int g; int main() { g=42; return g; }' > tmp.s
  $ cc -o tmp tmp.s
  $ ./tmp
  [42]

  $ mayocc 'int g; int get() { return g; } int main() { g=7; return get(); }' > tmp.s
  $ cc -o tmp tmp.s
  $ ./tmp
  [7]

  $ mayocc 'int g; int main() { int g; g=3; return g; }' > tmp.s
  $ cc -o tmp tmp.s
  $ ./tmp
  [3]

  $ mayocc 'int a[2]; int main() { a[1]=42; return a[1]; }' > tmp.s
  $ cc -o tmp tmp.s
  $ ./tmp
  [42]

Character types
  $ # A char occupies one byte but can be assigned and read like an integer.
  $ mayocc 'int main() { char x; x=42; return x; }' > tmp.s
  $ cc -o tmp tmp.s
  $ ./tmp
  [42]

  $ # Loading a signed char sign-extends it before integer arithmetic.
  $ mayocc 'int main() { char x; x=-1; return x+2; }' > tmp.s
  $ cc -o tmp tmp.s
  $ ./tmp
  [1]

  $ # Char array elements use one-byte addressing and storage.
  $ mayocc 'int main() { char x[3]; x[0]=1; x[1]=2; return sizeof(x); }' > tmp.s
  $ cc -o tmp tmp.s
  $ ./tmp
  [3]

  $ # A pointer to char loads and stores a single-byte object.
  $ mayocc 'int main() { char x; char *p; x=41; p=&x; *p=42; return *p; }' > tmp.s
  $ cc -o tmp tmp.s
  $ ./tmp
  [42]

  $ # Char parameters and return values cross a function-call boundary.
  $ mayocc 'char identity(char x) { return x; } int main() { return identity(42); }' > tmp.s
  $ cc -o tmp tmp.s
  $ ./tmp
  [42]

  $ # A global char is stored and loaded with its one-byte representation.
  $ mayocc 'char g; int main() { g=42; return g; }' > tmp.s
  $ cc -o tmp tmp.s
  $ ./tmp
  [42]

String literals
  $ # A string literal decays to a pointer to its first character.
  $ mayocc 'int main() { return "abc"[1]; }' > tmp.s
  $ cc -o tmp tmp.s
  $ ./tmp
  [98]

  $ # A string literal includes a trailing null character in its array size.
  $ mayocc 'int main() { return sizeof("abc"); }' > tmp.s
  $ cc -o tmp tmp.s
  $ ./tmp
  [4]

  $ # A string literal can be assigned to a char pointer and indexed through it.
  $ mayocc 'int main() { char *p; p="foo"; return p[2]; }' > tmp.s
  $ cc -o tmp tmp.s
  $ ./tmp
  [111]

  $ # Each string literal gets its own label in the read-only data section.
  $ mayocc 'int main() { return "a"[0]+"b"[0]; }' > tmp.s
  $ cc -o tmp tmp.s
  $ ./tmp
  [195]

Comments
  $ # Line comments are skipped through the end of the line.
  $ mayocc 'int main() { return 40; // ignored comment
  > return 42; }' > tmp.s
  $ cc -o tmp tmp.s
  $ ./tmp
  [40]

  $ # Block comments are treated as whitespace between tokens.
  $ mayocc 'int/* ignored */main() { return 42; }' > tmp.s
  $ cc -o tmp tmp.s
  $ ./tmp
  [42]

  $ # Comment markers inside string literals are not treated as comments.
  $ mayocc 'int main() { return "/* not a comment */"[0]; }' > tmp.s
  $ cc -o tmp tmp.s
  $ ./tmp
  [47]
