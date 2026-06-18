open! Base

let cmp_gen (cc : string) : string list =
  [ "        pop rdi"
  ; "        pop rax"
  ; "        cmp rax, rdi"
  ; Printf.sprintf "        set%s al" cc
  ; "        movzb rax, al"
  ; "        push rax"
  ]

let rec gen = function
  | Ast.Nd_num n ->
    [Printf.sprintf "        push %d" n]
  | Ast.Nd_add (l, r) ->
    gen l @ gen r
    @ [ "        pop rdi"; "        pop rax"; "        add rax, rdi"; "        push rax" ]
  | Ast.Nd_sub (l, r) ->
    gen l @ gen r
    @ [ "        pop rdi"; "        pop rax"; "        sub rax, rdi"; "        push rax" ]
  | Ast.Nd_mul (l, r) ->
    gen l @ gen r
    @ [ "        pop rdi"; "        pop rax"; "        imul rax, rdi"; "        push rax" ]
  | Ast.Nd_div (l, r) ->
    gen l @ gen r
    @ [ "        pop rdi"; "        pop rax"; "        cqo"; "        idiv rdi"; "        push rax" ]
  | Ast.Nd_eq (l, r) -> gen l @ gen r @ cmp_gen "e"
  | Ast.Nd_ne (l, r) -> gen l @ gen r @ cmp_gen "ne"
  | Ast.Nd_lt (l, r) -> gen l @ gen r @ cmp_gen "l"
  | Ast.Nd_le (l, r) -> gen l @ gen r @ cmp_gen "le"
  | Ast.Nd_gt (l, r) -> gen l @ gen r @ cmp_gen "g"
  | Ast.Nd_ge (l, r) -> gen l @ gen r @ cmp_gen "ge"
