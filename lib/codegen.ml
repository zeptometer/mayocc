open! Base

let var_offset (name : string) : int =
  (Char.to_int name.[0] - Char.to_int 'a' + 1) * 8

let gen_lval = function
  | Ast.Nd_lvar name ->
    let offset = var_offset name in
    [ "        mov rax, rbp"
    ; Printf.sprintf "        sub rax, %d" offset
    ; "        push rax"
    ]
  | _ -> Stdlib.failwith "not an lvalue"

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

let codegen (nodes : Ast.node list) : string list =
  [ "        push rbp"
  ; "        mov rbp, rsp"
  ; "        sub rsp, 208"
  ]
  @ List.concat_map ~f:(fun node -> gen node @ [ "        pop rax" ]) nodes
  @ [ "        mov rsp, rbp"; "        pop rbp"; "        ret" ]
