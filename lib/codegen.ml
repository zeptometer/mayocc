open! Base

let cmp_gen (cc : string) : string list =
  [ "        pop rdi"
  ; "        pop rax"
  ; "        cmp rax, rdi"
  ; Printf.sprintf "        set%s al" cc
  ; "        movzb rax, al"
  ; "        push rax"
  ]

let codegen (nodes : Ast.node list) (num_vars : int) : string list =
  let stack_size = num_vars * 8 in
  let gen_lval = function
    | Ast.Nd_lvar (_, offset) ->
      [ "        mov rax, rbp"
      ; Printf.sprintf "        sub rax, %d" offset
      ; "        push rax"
      ]
    | _ -> Stdlib.failwith "not an lvalue"
  in
  let rec gen = function
    | Ast.Nd_return e ->
      gen e
      @ [ "        pop rax"
        ; "        mov rsp, rbp"
        ; "        pop rbp"
        ; "        ret"
        ]
    | Ast.Nd_num n ->
      [Printf.sprintf "        push %d" n]
    | (Ast.Nd_lvar _) as n ->
      gen_lval n
      @ [ "        pop rax"; "        mov rax, [rax]"; "        push rax" ]
    | Ast.Nd_assign (lhs, rhs) ->
      gen_lval lhs @ gen rhs
      @ [ "        pop rdi"; "        pop rax"; "        mov [rax], rdi"; "        push rdi" ]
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
  in
  let body = List.concat_map ~f:(fun node -> gen node @ [ "        pop rax" ]) nodes in
  [ "        push rbp"
  ; "        mov rbp, rsp"
  ; Printf.sprintf "        sub rsp, %d" stack_size
  ]
  @ body
  @ [ "        mov rsp, rbp"; "        pop rbp"; "        ret" ]
