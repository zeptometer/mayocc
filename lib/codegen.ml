open! Base

let cmp_gen (cc : string) : string list =
  [ "        pop rdi"
  ; "        pop rax"
  ; "        cmp rax, rdi"
  ; Printf.sprintf "        set%s al" cc
  ; "        movzb rax, al"
  ; "        push rax"
  ]

let codegen (functions : Ast.function_def list) : string list =
  let label_counter = ref 0 in
  let new_label () =
    let n = !label_counter in
    label_counter := n + 1;
    n
  in
  let rec gen_lval = function
    | Ast.Nd_lvar (_, offset) ->
      [ "        mov rax, rbp"
      ; Printf.sprintf "        sub rax, %d" offset
      ; "        push rax"
      ]
    | Ast.Nd_deref e -> gen e
    | _ -> Stdlib.failwith "not an lvalue"
  and gen = function
    | Ast.Nd_return e ->
      gen e
      @ [ "        pop rax"
        ; "        mov rsp, rbp"
        ; "        pop rbp"
        ; "        ret"
        ]
    | Ast.Nd_if (cond, then_body, else_body) ->
      let label = new_label () in
      gen cond
      @ [ "        pop rax"
        ; "        cmp rax, 0"
        ; Printf.sprintf "        je .Lelse%d" label
        ]
      @ gen then_body
      @ (match else_body with
         | Some e ->
           [ Printf.sprintf "        jmp .Lend%d" label
           ; Printf.sprintf ".Lelse%d:" label
           ]
           @ gen e
           @ [ Printf.sprintf ".Lend%d:" label ]
         | None ->
           [ Printf.sprintf ".Lelse%d:" label
           ; "        push 0"
           ; Printf.sprintf ".Lend%d:" label
           ])
    | Ast.Nd_while (cond, body) ->
      let label = new_label () in
      [ Printf.sprintf ".Lbegin%d:" label ]
      @ gen cond
      @ [ "        pop rax"
        ; "        cmp rax, 0"
        ; Printf.sprintf "        je .Lend%d" label
        ]
      @ gen body @ [ "        pop rax" ]
      @ [ Printf.sprintf "        jmp .Lbegin%d" label
        ; Printf.sprintf ".Lend%d:" label
        ; "        push 0"
        ]
    | Ast.Nd_for (init, cond, inc, body) ->
      let label = new_label () in
      (match init with Some e -> gen e @ [ "        pop rax" ] | None -> [])
      @ [ Printf.sprintf ".Lbegin%d:" label ]
      @ (match cond with
         | Some e ->
           gen e
           @ [ "        pop rax"
             ; "        cmp rax, 0"
             ; Printf.sprintf "        je .Lend%d" label
             ]
         | None -> [])
      @ gen body @ [ "        pop rax" ]
      @ (match inc with Some e -> gen e @ [ "        pop rax" ] | None -> [])
      @ [ Printf.sprintf "        jmp .Lbegin%d" label
        ; Printf.sprintf ".Lend%d:" label
        ; "        push 0"
        ]
    | Ast.Nd_block nodes ->
      List.concat_map nodes ~f:(fun node -> gen node @ [ "        pop rax" ])
      @ [ "        push 0" ]
    | Ast.Nd_num n ->
      [Printf.sprintf "        push %d" n]
    | (Ast.Nd_lvar _) as n ->
      gen_lval n
      @ [ "        pop rax"; "        mov rax, [rax]"; "        push rax" ]
    | Ast.Nd_addr e -> gen_lval e
    | Ast.Nd_deref e ->
      gen_lval (Ast.Nd_deref e)
      @ [ "        pop rax"; "        mov rax, [rax]"; "        push rax" ]
    | Ast.Nd_funcall (name, args) ->
      let arg_regs = ["rdi"; "rsi"; "rdx"; "rcx"; "r8"; "r9"] in
      if Int.(List.length args > List.length arg_regs) then
        Stdlib.failwith "too many function arguments";
      let label = new_label () in
      let arg_code = List.concat_map args ~f:gen in
      let pop_args =
        List.mapi (List.rev args) ~f:(fun i _ ->
            let reg = List.nth_exn arg_regs Int.(List.length args - i - 1) in
            Printf.sprintf "        pop %s" reg)
      in
      arg_code @ pop_args
      @ [ "        test rsp, 8"
        ; Printf.sprintf "        jnz .Lcall_align%d" label
        ; Printf.sprintf "        call %s" name
        ; Printf.sprintf "        jmp .Lcall_end%d" label
        ; Printf.sprintf ".Lcall_align%d:" label
        ; "        sub rsp, 8"
        ; Printf.sprintf "        call %s" name
        ; "        add rsp, 8"
        ; Printf.sprintf ".Lcall_end%d:" label
        ; "        push rax"
        ]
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
  let gen_function (function_def : Ast.function_def) : string list =
    let stack_size = function_def.num_vars * 8 in
    let arg_regs = ["rdi"; "rsi"; "rdx"; "rcx"; "r8"; "r9"] in
    if Int.(List.length function_def.params > List.length arg_regs) then
      Stdlib.failwith "too many function parameters";
    let params =
      List.mapi function_def.params ~f:(fun i _ ->
          Printf.sprintf "        mov [rbp-%d], %s" ((i + 1) * 8)
            (List.nth_exn arg_regs i))
    in
    let body =
      List.concat_map ~f:(fun node -> gen node @ [ "        pop rax" ]) function_def.body
    in
    [ function_def.name ^ ":"
    ; "        push rbp"
    ; "        mov rbp, rsp"
    ]
    @ params
    @ [Printf.sprintf "        sub rsp, %d" stack_size]
    @ body
    @ [ "        mov rsp, rbp"; "        pop rbp"; "        ret" ]
  in
  List.concat_map functions ~f:gen_function
