open! Base

let cmp_gen (cc : string) : string list =
  [ "        pop rdi"
  ; "        pop rax"
  ; "        cmp rax, rdi"
  ; Printf.sprintf "        set%s al" cc
  ; "        movzb rax, al"
  ; "        push rax"
  ]
;;

let codegen
      (strings : Ast.string_literal list)
      (globals : Ast.global list)
      (functions : Typed_ast.function_def list)
  : string list
  =
  let label_counter = ref 0 in
  let new_label () =
    let n = !label_counter in
    label_counter := n + 1;
    n
  in
  let pointer_offset_code (left : Typed_ast.expr) (right : Typed_ast.expr) =
    match Typed_ast.type_of left, Typed_ast.type_of right with
    | Type.Ty_ptr pointee, Type.Ty_int ->
      [ Printf.sprintf "        imul rdi, %d" (Type.size_of pointee) ]
    | Type.Ty_int, Type.Ty_ptr pointee ->
      [ Printf.sprintf "        imul rax, %d" (Type.size_of pointee) ]
    | _ -> []
  in
  let pointer_difference_code (left : Typed_ast.expr) (right : Typed_ast.expr) =
    match Typed_ast.type_of left, Typed_ast.type_of right with
    | Type.Ty_ptr pointee, Type.Ty_ptr _ ->
      [ "        sub rax, rdi"
      ; Printf.sprintf "        mov rdi, %d" (Type.size_of pointee)
      ; "        cqo"
      ; "        idiv rdi"
      ]
    | _ -> pointer_offset_code left right @ [ "        sub rax, rdi" ]
  in
  let load_code typ =
    match typ with
    | Type.Ty_int -> [ "        movsxd rax, dword ptr [rax]" ]
    | Type.Ty_char -> [ "        movsx rax, byte ptr [rax]" ]
    | Type.Ty_ptr _ -> [ "        mov rax, qword ptr [rax]" ]
    | Type.Ty_array _ -> Stdlib.failwith "cannot load an array value"
  in
  let store_code typ =
    match typ with
    | Type.Ty_int -> [ "        mov dword ptr [rax], edi" ]
    | Type.Ty_char -> [ "        mov byte ptr [rax], dil" ]
    | Type.Ty_ptr _ -> [ "        mov qword ptr [rax], rdi" ]
    | Type.Ty_array _ -> Stdlib.failwith "cannot store an array value"
  in
  let rec gen_lval (node : Typed_ast.expr) =
    match node with
    | Typed_ast.Nd_lvar { offset; _ } ->
      [ "        mov rax, rbp"
      ; Printf.sprintf "        sub rax, %d" offset
      ; "        push rax"
      ]
    | Typed_ast.Nd_gvar { name; _ } ->
      [ Printf.sprintf "        lea rax, [rip + %s]" name; "        push rax" ]
    | Typed_ast.Nd_string { label; _ } ->
      [ Printf.sprintf "        lea rax, [rip + %s]" label; "        push rax" ]
    | Typed_ast.Nd_deref { operand = e; _ } -> gen_expr e
    | _ -> Stdlib.failwith "not an lvalue"
  and gen_expr (node : Typed_ast.expr) =
    match node with
    | Typed_ast.Nd_num { value = n; _ } -> [ Printf.sprintf "        push %d" n ]
    (* Both int-to-char and char-to-int use the same normalization for signed char. *)
    | Typed_ast.Nd_cast { operand; _ } ->
      gen_expr operand
      @ [ "        pop rax"; "        movsx rax, al"; "        push rax" ]
    | Typed_ast.Nd_string _ -> gen_lval node
    | Typed_ast.Nd_lvar _ ->
      gen_lval node
      @ [ "        pop rax" ]
      @ load_code (Typed_ast.type_of node)
      @ [ "        push rax" ]
    | Typed_ast.Nd_gvar _ ->
      gen_lval node
      @ [ "        pop rax" ]
      @ load_code (Typed_ast.type_of node)
      @ [ "        push rax" ]
    | Typed_ast.Nd_addr { operand = e; _ } -> gen_lval e
    | Typed_ast.Nd_deref _ ->
      gen_lval node
      @ [ "        pop rax" ]
      @ load_code (Typed_ast.type_of node)
      @ [ "        push rax" ]
    | Typed_ast.Nd_funcall { name; args; _ } ->
      let arg_regs = [ "rdi"; "rsi"; "rdx"; "rcx"; "r8"; "r9" ] in
      if Int.(List.length args > List.length arg_regs)
      then Stdlib.failwith "too many function arguments";
      let label = new_label () in
      let arg_code = List.concat_map args ~f:gen_expr in
      let pop_args =
        List.mapi (List.rev args) ~f:(fun i _ ->
          let reg = List.nth_exn arg_regs Int.(List.length args - i - 1) in
          Printf.sprintf "        pop %s" reg)
      in
      arg_code
      @ pop_args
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
    | Typed_ast.Nd_assign { lhs; rhs; _ } ->
      gen_lval lhs
      @ gen_expr rhs
      @ [ "        pop rdi"; "        pop rax" ]
      @ store_code (Typed_ast.type_of lhs)
      @ [ "        push rdi" ]
    | Typed_ast.Nd_add { left = l; right = r; _ } ->
      gen_expr l
      @ gen_expr r
      @ [ "        pop rdi"; "        pop rax" ]
      @ pointer_offset_code l r
      @ [ "        add rax, rdi"; "        push rax" ]
    | Typed_ast.Nd_sub { left = l; right = r; _ } ->
      gen_expr l
      @ gen_expr r
      @ [ "        pop rdi"; "        pop rax" ]
      @ pointer_difference_code l r
      @ [ "        push rax" ]
    | Typed_ast.Nd_mul { left = l; right = r; _ } ->
      gen_expr l
      @ gen_expr r
      @ [ "        pop rdi"
        ; "        pop rax"
        ; "        imul rax, rdi"
        ; "        push rax"
        ]
    | Typed_ast.Nd_div { left = l; right = r; _ } ->
      gen_expr l
      @ gen_expr r
      @ [ "        pop rdi"
        ; "        pop rax"
        ; "        cqo"
        ; "        idiv rdi"
        ; "        push rax"
        ]
    | Typed_ast.Nd_eq { left = l; right = r; _ } -> gen_expr l @ gen_expr r @ cmp_gen "e"
    | Typed_ast.Nd_ne { left = l; right = r; _ } -> gen_expr l @ gen_expr r @ cmp_gen "ne"
    | Typed_ast.Nd_lt { left = l; right = r; _ } -> gen_expr l @ gen_expr r @ cmp_gen "l"
    | Typed_ast.Nd_le { left = l; right = r; _ } -> gen_expr l @ gen_expr r @ cmp_gen "le"
    | Typed_ast.Nd_gt { left = l; right = r; _ } -> gen_expr l @ gen_expr r @ cmp_gen "g"
    | Typed_ast.Nd_ge { left = l; right = r; _ } -> gen_expr l @ gen_expr r @ cmp_gen "ge"
  and gen_stmt (statement : Typed_ast.stmt) =
    match statement with
    | Typed_ast.Stmt_expr { expr = expression } -> gen_expr expression
    | Typed_ast.Stmt_return { expr = e } ->
      gen_expr e
      @ [ "        pop rax"; "        mov rsp, rbp"; "        pop rbp"; "        ret" ]
    | Typed_ast.Stmt_if
        { condition = cond; then_branch = then_body; else_branch = else_body } ->
      let label = new_label () in
      gen_expr cond
      @ [ "        pop rax"
        ; "        cmp rax, 0"
        ; Printf.sprintf "        je .Lelse%d" label
        ]
      @ gen_stmt then_body
      @
        (match else_body with
        | Some e ->
          [ Printf.sprintf "        jmp .Lend%d" label; Printf.sprintf ".Lelse%d:" label ]
          @ gen_stmt e
          @ [ Printf.sprintf ".Lend%d:" label ]
        | None ->
          [ Printf.sprintf ".Lelse%d:" label
          ; "        push 0"
          ; Printf.sprintf ".Lend%d:" label
          ])
    | Typed_ast.Stmt_while { condition = cond; body } ->
      let label = new_label () in
      [ Printf.sprintf ".Lbegin%d:" label ]
      @ gen_expr cond
      @ [ "        pop rax"
        ; "        cmp rax, 0"
        ; Printf.sprintf "        je .Lend%d" label
        ]
      @ gen_stmt body
      @ [ "        pop rax" ]
      @ [ Printf.sprintf "        jmp .Lbegin%d" label
        ; Printf.sprintf ".Lend%d:" label
        ; "        push 0"
        ]
    | Typed_ast.Stmt_for { init; condition = cond; increment = inc; body } ->
      let label = new_label () in
      (match init with
       | Some e -> gen_expr e @ [ "        pop rax" ]
       | None -> [])
      @ [ Printf.sprintf ".Lbegin%d:" label ]
      @ (match cond with
         | Some e ->
           gen_expr e
           @ [ "        pop rax"
             ; "        cmp rax, 0"
             ; Printf.sprintf "        je .Lend%d" label
             ]
         | None -> [])
      @ gen_stmt body
      @ [ "        pop rax" ]
      @ (match inc with
         | Some e -> gen_expr e @ [ "        pop rax" ]
         | None -> [])
      @ [ Printf.sprintf "        jmp .Lbegin%d" label
        ; Printf.sprintf ".Lend%d:" label
        ; "        push 0"
        ]
    | Typed_ast.Stmt_block { statements } ->
      List.concat_map statements ~f:(fun statement ->
        gen_stmt statement @ [ "        pop rax" ])
      @ [ "        push 0" ]
  in
  let gen_function (function_def : Typed_ast.function_def) : string list =
    let stack_size = function_def.stack_size in
    let arg_regs = [ "rdi"; "rsi"; "rdx"; "rcx"; "r8"; "r9" ] in
    let param_regs =
      [ "rdi", "edi", "dil"
      ; "rsi", "esi", "sil"
      ; "rdx", "edx", "dl"
      ; "rcx", "ecx", "cl"
      ; "r8", "r8d", "r8b"
      ; "r9", "r9d", "r9b"
      ]
    in
    if Int.(List.length function_def.params > List.length arg_regs)
    then Stdlib.failwith "too many function parameters";
    let rec parameter_offsets offset = function
      | [] -> []
      | (_, typ) :: params ->
        let offset = offset + Type.size_of typ in
        offset :: parameter_offsets offset params
    in
    let parameter_offsets = parameter_offsets 8 function_def.params in
    let params =
      List.mapi parameter_offsets ~f:(fun i offset ->
        let _, typ = List.nth_exn function_def.params i in
        let register, int_register, byte_register = List.nth_exn param_regs i in
        match typ with
        | Type.Ty_int ->
          Printf.sprintf "        mov dword ptr [rbp-%d], %s" offset int_register
        | Type.Ty_char ->
          Printf.sprintf "        mov byte ptr [rbp-%d], %s" offset byte_register
        | Type.Ty_ptr _ ->
          Printf.sprintf "        mov qword ptr [rbp-%d], %s" offset register
        | Type.Ty_array _ -> Stdlib.failwith "array parameters are not supported")
    in
    let body =
      List.concat_map
        ~f:(fun statement -> gen_stmt statement @ [ "        pop rax" ])
        function_def.body
    in
    [ function_def.name ^ ":"; "        push rbp"; "        mov rbp, rsp" ]
    @ params
    @ [ Printf.sprintf "        sub rsp, %d" stack_size ]
    @ body
    @ [ "        mov rsp, rbp"; "        pop rbp"; "        ret" ]
  in
  let global_data =
    List.map globals ~f:(fun (name, typ) ->
      Printf.sprintf ".comm %s,%d,%d" name (Type.size_of typ) (min 8 (Type.size_of typ)))
  in
  let string_data =
    if List.is_empty strings
    then []
    else
      [ ".section .rodata" ]
      @ List.concat_map strings ~f:(fun { Ast.label; value } ->
        let bytes =
          String.to_list value @ [ '\000' ]
          |> List.map ~f:(fun c -> Int.to_string (Char.to_int c))
        in
        [ label ^ ":"; ".byte " ^ String.concat ~sep:", " bytes ])
  in
  global_data @ string_data @ [ ".text" ] @ List.concat_map functions ~f:gen_function
;;
