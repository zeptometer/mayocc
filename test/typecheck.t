Type checking
  $ # Assignment and dereference between int and int* succeed
  $ mayocc 'int main() { int x; int *p; x=1; p=&x; return *p; }' > /dev/null

  $ # Integer arithmetic and comparisons succeed
  $ mayocc 'int main() { int x; x=1+2*3; return x == 7; }' > /dev/null

  $ # Integer multiplication and division succeed
  $ mayocc 'int main() { return 6*7/2; }' > /dev/null

  $ # Integer addition succeeds
  $ mayocc 'int main() { return 1+2; }' > /dev/null

  $ # Integer subtraction succeeds
  $ mayocc 'int main() { return 5-2; }' > /dev/null

  $ # Unary plus and minus succeed
  $ mayocc 'int main() { return -(-3); }' > /dev/null

  $ # sizeof expressions produce an integer result
  $ mayocc 'int main() { int *p; return sizeof(p)+sizeof(*p)+sizeof(1); }' > /dev/null

  $ # Arrays decay to pointers in ordinary expressions
  $ mayocc 'int main() { int a[2]; int *p; p=a; return 0; }' > /dev/null

  $ # Equality and relational comparisons succeed
  $ mayocc 'int main() { return (1==1)+(1!=2)+(1<2)+(1<=2)+(2>1)+(2>=1); }' > /dev/null

  $ # Address-of accepts variables and dereference accepts pointers
  $ mayocc 'int main() { int x; int *p; p=&x; *p=42; return x; }' > /dev/null

  $ # Address-of also accepts a dereference expression
  $ mayocc 'int main() { int x; int *p; int *q; p=&x; q=&*p; return *q; }' > /dev/null

  $ # An int cannot be dereferenced
  $ mayocc 'int main() { int x; return *x; }' 2>&1
  cannot dereference an int
  [1]

  $ # A pointer can be dereferenced repeatedly
  $ mayocc 'int main() { int x; int *p; int **pp; x=1; p=&x; pp=&p; return **pp; }' > /dev/null

  $ # An int* function cannot return an int
  $ mayocc 'int *main() { int x; return x; }' 2>&1
  return type mismatch
  [1]

  $ # An int function cannot return an int*
  $ mayocc 'int main() { int x; return &x; }' 2>&1
  return type mismatch
  [1]

  $ # An int function can return an int expression
  $ mayocc 'int main() { int x; x=42; return x; }' > /dev/null

  $ # An int cannot be assigned to an int* variable
  $ mayocc 'int main() { int x; int *p; p=x; return 0; }' 2>&1
  assignment type mismatch
  [1]

  $ # Pointer assignment accepts a pointer of the same type
  $ mayocc 'int main() { int x; int *p; int *q; p=&x; q=p; return *q; }' > /dev/null

  $ # Different pointer indirection levels cannot be assigned
  $ mayocc 'int main() { int x; int *p; int **pp; p=&x; pp=p; return 0; }' 2>&1
  assignment type mismatch
  [1]

  $ # Pointer arguments and pointer return values succeed
  $ mayocc 'int *identity(int *p) { return p; } int main() { int x; int *p; p=identity(&x); return *p; }' > /dev/null

  $ # Function arguments accept matching pointer and integer types
  $ mayocc 'int f(int *p, int x) { return x; } int main() { int x; return f(&x, 3); }' > /dev/null

  $ # Function arguments reject different pointer indirection levels
  $ mayocc 'int f(int **pp) { return 0; } int main() { int x; int *p; p=&x; return f(p); }' 2>&1
  argument type mismatch for f
  [1]

  $ # Pointer and integer addition/subtraction type-checks
  $ mayocc 'int main() { int x; int *p; p=&x; p=p+1; p=1+p; return 0; }' > /dev/null

  $ # Pointer and integer subtraction type-checks
  $ mayocc 'int main() { int x; int *p; p=&x; p=p-1; return 0; }' > /dev/null

  $ # Same-type pointer subtraction produces an integer
  $ mayocc 'int main() { int x; int y; int *p; int *q; p=&x; q=&y; return p-q; }' > /dev/null

  $ # The operand of address-of must be an lvalue
  $ mayocc 'int main() { return &1; }' 2>&1
  not an lvalue
  [1]

  $ # Multiplication operands must be integers
  $ mayocc 'int main() { int x; return x * &x; }' 2>&1
  arithmetic requires integers
  [1]

  $ # Pointers cannot be added to each other
  $ mayocc 'int main() { int x; int *p; p=&x; return p + p; }' 2>&1
  invalid pointer arithmetic
  [1]

  $ # Pointer subtraction requires matching pointer types
  $ mayocc 'int main() { int x; int *p; int **pp; p=&x; pp=&p; return p-pp; }' 2>&1
  invalid pointer arithmetic
  [1]

  $ # Equal pointer types can be compared
  $ mayocc 'int main() { int x; int *p; p=&x; return p == p; }' > /dev/null

  $ # Function argument types must match
  $ mayocc 'int f(int *p) { return 0; } int main() { int x; return f(x); }' 2>&1
  argument type mismatch for f
  [1]

  $ # A function accepts the declared number of matching arguments
  $ mayocc 'int f(int x) { return x; } int main() { return f(3); }' > /dev/null

  $ # Function argument counts must match
  $ mayocc 'int f(int x) { return x; } int main() { return f(); }' 2>&1
  wrong number of arguments for f
  [1]

  $ # Equal integer types can be compared
  $ mayocc 'int main() { int x; x=1; return x < 2; }' > /dev/null

  $ # Comparison operand types must match
  $ mayocc 'int main() { int x; int *p; p=&x; return p == x; }' 2>&1
  comparison type mismatch
  [1]

  $ # Pointers cannot be multiplied
  $ mayocc 'int main() { int x; int *p; p=&x; p=p*p; return 0; }' 2>&1
  arithmetic requires integers
  [1]

  $ # Distinct local variables can coexist
  $ mayocc 'int main() { int x; int y; x=1; y=2; return x+y; }' > /dev/null

  $ # for loops may omit initialization, condition, and increment
  $ mayocc 'int main() { for (;;) { return 0; } }' > /dev/null

  $ # Local variables cannot be declared twice
  $ mayocc 'int main() { int x; int x; return 0; }' 2>&1
  duplicate variable: x
  [1]

  $ # Undeclared variables cannot be used
  $ mayocc 'int main() { return missing; }' 2>&1
  undefined variable: missing
  [1]

  $ # Declared variables can be used after initialization
  $ mayocc 'int main() { int value; value=1; return value; }' > /dev/null

  $ # Functions cannot be defined twice
  $ mayocc 'int main() { return 0; } int main() { return 1; }' 2>&1
  duplicate function: main
  [1]

  $ # Distinct functions can be defined and called
  $ mayocc 'int first() { return 1; } int second() { return first(); } int main() { return second(); }' > /dev/null
