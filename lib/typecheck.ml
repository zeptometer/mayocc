open! Base

let typecheck (globals : Ast.global list) (functions : Ast.function_def list)
  : Typed_ast.function_def list
  =
  let signatures =
    List.fold
      functions
      ~init:(Map.empty (module String))
      ~f:(fun map function_def ->
        if Map.mem map function_def.name
        then Stdlib.failwith (Printf.sprintf "duplicate function: %s" function_def.name)
        else Map.set map ~key:function_def.name ~data:function_def)
  in
  let globals = Map.of_alist_exn (module String) globals in
  let check_function (function_def : Ast.function_def) : Typed_ast.function_def =
    let variables =
      List.fold
        (function_def.params @ function_def.locals)
        ~init:(Map.empty (module String))
        ~f:(fun map (name, typ) ->
          if Map.mem map name
          then Stdlib.failwith (Printf.sprintf "duplicate variable: %s" name)
          else Map.set map ~key:name ~data:typ)
    in
    let find_variable name =
      match Map.find variables name with
      | Some typ -> typ
      | None ->
        (match Map.find globals name with
         | Some typ -> typ
         | None -> Stdlib.failwith (Printf.sprintf "undefined variable: %s" name))
    in
    let decay_array expression =
      match Typed_ast.type_of expression with
      | Type.Ty_array (element_type, _) ->
        Typed_ast.Nd_addr { typ = Type.Ty_ptr element_type; operand = expression }
      | _ -> expression
    in
    let convert_to typ expression =
      let actual = Typed_ast.type_of expression in
      if Type.equal typ actual
      then expression
      else if Type.is_integer typ && Type.is_integer actual
      then Typed_ast.Nd_cast { typ; operand = expression }
      else Stdlib.failwith "incompatible types"
    in
    let promote_integer expression =
      match Typed_ast.type_of expression with
      | Type.Ty_char -> convert_to Type.Ty_int expression
      | Type.Ty_int -> expression
      | _ -> expression
    in
    let check_string label length =
      Typed_ast.Nd_string { typ = Type.Ty_array (Type.Ty_char, length); label }
    in
    let rec check_lvalue = function
      | Ast.Nd_lvar { name; offset } ->
        if Map.mem variables name
        then (
          let typ = find_variable name in
          Typed_ast.Nd_lvar { typ; name; offset })
        else (
          match Map.find globals name with
          | Some typ -> Typed_ast.Nd_gvar { typ; name }
          | None -> Stdlib.failwith (Printf.sprintf "undefined variable: %s" name))
      | Ast.Nd_gvar { name } ->
        (match Map.find globals name with
         | Some typ -> Typed_ast.Nd_gvar { typ; name }
         | None -> Stdlib.failwith (Printf.sprintf "undefined variable: %s" name))
      | Ast.Nd_deref { operand = expression } ->
        let checked = check_expr expression in
        (match Typed_ast.type_of checked with
         | Type.Ty_ptr typ -> Typed_ast.Nd_deref { typ; operand = checked }
         | Type.Ty_int | Type.Ty_char -> Stdlib.failwith "cannot dereference an int"
         | Type.Ty_array _ -> Stdlib.failwith "cannot dereference an array")
      | _ -> Stdlib.failwith "not an lvalue"
    and check_expr = function
      | Ast.Nd_num { value = n } -> Typed_ast.Nd_num { typ = Type.Ty_int; value = n }
      | Ast.Nd_string { label; length } -> decay_array (check_string label length)
      | Ast.Nd_lvar _ as expression -> decay_array (check_lvalue expression)
      | Ast.Nd_gvar { name } ->
        (match Map.find globals name with
         | Some typ -> decay_array (Typed_ast.Nd_gvar { typ; name })
         | None -> Stdlib.failwith (Printf.sprintf "undefined variable: %s" name))
      | Ast.Nd_addr { operand = expression } ->
        let checked = check_lvalue expression in
        Typed_ast.Nd_addr
          { typ = Type.Ty_ptr (Typed_ast.type_of checked); operand = checked }
      | Ast.Nd_deref { operand = expression } ->
        decay_array (check_lvalue (Ast.Nd_deref { operand = expression }))
      | Ast.Nd_sizeof { operand = expression } ->
        let checked =
          match expression with
          | Ast.Nd_lvar _ -> check_lvalue expression
          | Ast.Nd_deref _ -> check_lvalue expression
          | Ast.Nd_string { label; length } -> check_string label length
          | _ -> check_expr expression
        in
        Typed_ast.Nd_num
          { typ = Type.Ty_int; value = Type.size_of (Typed_ast.type_of checked) }
      | Ast.Nd_funcall { name; args } ->
        let checked_args = List.map args ~f:check_expr in
        let return_type, params =
          match Map.find signatures name with
          | Some called -> called.return_type, Some called.params
          | None -> Type.Ty_int, None
        in
        let checked_args =
          match params with
          | None -> checked_args
          | Some params ->
            if not Int.(List.length params = List.length checked_args)
            then Stdlib.failwith (Printf.sprintf "wrong number of arguments for %s" name);
            List.map2_exn params checked_args ~f:(fun (_, expected) actual ->
              try convert_to expected actual with
              | Failure _ ->
                Stdlib.failwith (Printf.sprintf "argument type mismatch for %s" name))
        in
        Typed_ast.Nd_funcall { typ = return_type; name; args = checked_args }
      | Ast.Nd_assign { lhs; rhs } ->
        let checked_lhs = check_lvalue lhs in
        let checked_rhs = check_expr rhs in
        let checked_rhs =
          try convert_to (Typed_ast.type_of checked_lhs) checked_rhs with
          | Failure _ -> Stdlib.failwith "assignment type mismatch"
        in
        Typed_ast.Nd_assign
          { typ = Typed_ast.type_of checked_lhs; lhs = checked_lhs; rhs = checked_rhs }
      | (Ast.Nd_add { left; right } | Ast.Nd_sub { left; right }) as expression ->
        let checked_left = promote_integer (check_expr left) in
        let checked_right = promote_integer (check_expr right) in
        let typ =
          match Typed_ast.type_of checked_left, Typed_ast.type_of checked_right with
          | Type.Ty_int, Type.Ty_int -> Type.Ty_int
          | Type.Ty_ptr _, Type.Ty_int -> Typed_ast.type_of checked_left
          | Type.Ty_int, Type.Ty_ptr _ -> Typed_ast.type_of checked_right
          | Type.Ty_ptr left_type, Type.Ty_ptr right_type ->
            (match expression with
             | Ast.Nd_sub _ when Type.equal left_type right_type -> Type.Ty_int
             | _ -> Stdlib.failwith "invalid pointer arithmetic")
          | _ -> Stdlib.failwith "invalid pointer arithmetic"
        in
        let desc =
          match expression with
          | Ast.Nd_add _ ->
            Typed_ast.Nd_add { typ; left = checked_left; right = checked_right }
          | Ast.Nd_sub _ ->
            Typed_ast.Nd_sub { typ; left = checked_left; right = checked_right }
          | _ -> Stdlib.failwith "unreachable"
        in
        desc
      | (Ast.Nd_mul { left; right } | Ast.Nd_div { left; right }) as expression ->
        let checked_left = promote_integer (check_expr left) in
        let checked_right = promote_integer (check_expr right) in
        (match Typed_ast.type_of checked_left, Typed_ast.type_of checked_right with
         | Type.Ty_int, Type.Ty_int -> ()
         | _ -> Stdlib.failwith "arithmetic requires integers");
        let desc =
          match expression with
          | Ast.Nd_mul _ ->
            Typed_ast.Nd_mul
              { typ = Type.Ty_int; left = checked_left; right = checked_right }
          | Ast.Nd_div _ ->
            Typed_ast.Nd_div
              { typ = Type.Ty_int; left = checked_left; right = checked_right }
          | _ -> Stdlib.failwith "unreachable"
        in
        desc
      | ( Ast.Nd_eq { left; right }
        | Ast.Nd_ne { left; right }
        | Ast.Nd_lt { left; right }
        | Ast.Nd_le { left; right }
        | Ast.Nd_gt { left; right }
        | Ast.Nd_ge { left; right } ) as expression ->
        let checked_left = promote_integer (check_expr left) in
        let checked_right = promote_integer (check_expr right) in
        if
          not
            (Type.equal
               (Typed_ast.type_of checked_left)
               (Typed_ast.type_of checked_right))
        then Stdlib.failwith "comparison type mismatch";
        let desc =
          match expression with
          | Ast.Nd_eq _ ->
            Typed_ast.Nd_eq
              { typ = Type.Ty_int; left = checked_left; right = checked_right }
          | Ast.Nd_ne _ ->
            Typed_ast.Nd_ne
              { typ = Type.Ty_int; left = checked_left; right = checked_right }
          | Ast.Nd_lt _ ->
            Typed_ast.Nd_lt
              { typ = Type.Ty_int; left = checked_left; right = checked_right }
          | Ast.Nd_le _ ->
            Typed_ast.Nd_le
              { typ = Type.Ty_int; left = checked_left; right = checked_right }
          | Ast.Nd_gt _ ->
            Typed_ast.Nd_gt
              { typ = Type.Ty_int; left = checked_left; right = checked_right }
          | Ast.Nd_ge _ ->
            Typed_ast.Nd_ge
              { typ = Type.Ty_int; left = checked_left; right = checked_right }
          | _ -> Stdlib.failwith "unreachable"
        in
        desc
    and check_stmt = function
      | Ast.Stmt_expr { expr = expression } ->
        Typed_ast.Stmt_expr { expr = check_expr expression }
      | Ast.Stmt_return { expr = expression } ->
        let checked = check_expr expression in
        let checked =
          try convert_to function_def.return_type checked with
          | Failure _ -> Stdlib.failwith "return type mismatch"
        in
        Typed_ast.Stmt_return { expr = checked }
      | Ast.Stmt_if { condition; then_branch; else_branch } ->
        Typed_ast.Stmt_if
          { condition = check_expr condition
          ; then_branch = check_stmt then_branch
          ; else_branch = Option.map else_branch ~f:check_stmt
          }
      | Ast.Stmt_while { condition; body } ->
        Typed_ast.Stmt_while { condition = check_expr condition; body = check_stmt body }
      | Ast.Stmt_for { init; condition; increment; body } ->
        Typed_ast.Stmt_for
          { init = Option.map init ~f:check_expr
          ; condition = Option.map condition ~f:check_expr
          ; increment = Option.map increment ~f:check_expr
          ; body = check_stmt body
          }
      | Ast.Stmt_block { statements } ->
        Typed_ast.Stmt_block { statements = List.map statements ~f:check_stmt }
    in
    let body = List.map function_def.body ~f:check_stmt in
    { Typed_ast.name = function_def.name
    ; params = function_def.params
    ; return_type = function_def.return_type
    ; locals = function_def.locals
    ; body
    ; num_vars = function_def.num_vars
    ; stack_size = function_def.stack_size
    }
  in
  List.map functions ~f:check_function
;;
