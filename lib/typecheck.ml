open! Base

let same_type left right =
  let rec loop left right =
    match left, right with
    | Ast.Ty_int, Ast.Ty_int -> true
    | Ast.Ty_ptr left, Ast.Ty_ptr right -> loop left right
    | _ -> false
  in
  loop left right

let typecheck (functions : Ast.function_def list) : Typed_ast.function_def list =
  let signatures =
    List.fold functions ~init:(Map.empty (module String)) ~f:(fun map function_def ->
        if Map.mem map function_def.name then
          Stdlib.failwith (Printf.sprintf "duplicate function: %s" function_def.name)
        else
          Map.set map ~key:function_def.name ~data:function_def)
  in
  let check_function (function_def : Ast.function_def) : Typed_ast.function_def =
    let variables =
      List.fold (function_def.params @ function_def.locals)
        ~init:(Map.empty (module String)) ~f:(fun map (name, typ) ->
          if Map.mem map name then
            Stdlib.failwith (Printf.sprintf "duplicate variable: %s" name)
          else
            Map.set map ~key:name ~data:typ)
    in
    let find_variable name =
      match Map.find variables name with
      | Some typ -> typ
      | None -> Stdlib.failwith (Printf.sprintf "undefined variable: %s" name)
    in
    let rec check_lvalue = function
      | Ast.Nd_lvar (name, offset) ->
        let typ = find_variable name in
        {Typed_ast.typ; desc = Typed_ast.Nd_lvar (name, offset)}
      | Ast.Nd_deref expression ->
        let checked = check expression in
        (match checked.Typed_ast.typ with
         | Ast.Ty_ptr typ ->
           {Typed_ast.typ; desc = Typed_ast.Nd_deref checked}
         | Ast.Ty_int -> Stdlib.failwith "cannot dereference an int")
      | _ -> Stdlib.failwith "not an lvalue"
    and check = function
      | Ast.Nd_num n -> {Typed_ast.typ = Ast.Ty_int; desc = Typed_ast.Nd_num n}
      | Ast.Nd_lvar _ as node -> check_lvalue node
      | Ast.Nd_addr expression ->
        let checked = check_lvalue expression in
        { Typed_ast.typ = Ast.Ty_ptr checked.Typed_ast.typ
        ; desc = Typed_ast.Nd_addr checked
        }
      | Ast.Nd_deref expression -> check_lvalue (Ast.Nd_deref expression)
      | Ast.Nd_funcall (name, args) ->
        let checked_args = List.map args ~f:check in
        let return_type, params =
          match Map.find signatures name with
          | Some called -> called.return_type, Some called.params
          | None -> Ast.Ty_int, None
        in
        (match params with
         | Some params when not (Int.(List.length params = List.length checked_args)) ->
           Stdlib.failwith (Printf.sprintf "wrong number of arguments for %s" name)
         | Some params ->
           List.iter2_exn params checked_args ~f:(fun (_, expected) actual ->
               if not (same_type expected actual.Typed_ast.typ) then
                 Stdlib.failwith (Printf.sprintf "argument type mismatch for %s" name))
         | None -> ());
        {Typed_ast.typ = return_type; desc = Typed_ast.Nd_funcall (name, checked_args)}
      | Ast.Nd_assign (lhs, rhs) ->
        let checked_lhs = check_lvalue lhs in
        let checked_rhs = check rhs in
        if not (same_type checked_lhs.Typed_ast.typ checked_rhs.Typed_ast.typ) then
          Stdlib.failwith "assignment type mismatch";
        {Typed_ast.typ = checked_lhs.Typed_ast.typ; desc = Typed_ast.Nd_assign (checked_lhs, checked_rhs)}
      | Ast.Nd_add (left, right) | Ast.Nd_sub (left, right) as expression ->
        let checked_left = check left in
        let checked_right = check right in
        let typ =
          match checked_left.Typed_ast.typ, checked_right.Typed_ast.typ with
          | Ast.Ty_int, Ast.Ty_int -> Ast.Ty_int
          | Ast.Ty_ptr _, Ast.Ty_int -> checked_left.Typed_ast.typ
          | Ast.Ty_int, Ast.Ty_ptr _ -> checked_right.Typed_ast.typ
          | Ast.Ty_ptr _, Ast.Ty_ptr _ ->
            Stdlib.failwith "invalid pointer arithmetic"
        in
        let desc =
          match expression with
          | Ast.Nd_add _ -> Typed_ast.Nd_add (checked_left, checked_right)
          | Ast.Nd_sub _ -> Typed_ast.Nd_sub (checked_left, checked_right)
          | _ -> Stdlib.failwith "unreachable"
        in
        {Typed_ast.typ; desc}
      | Ast.Nd_mul (left, right) | Ast.Nd_div (left, right) as expression ->
        let checked_left = check left in
        let checked_right = check right in
        (match checked_left.Typed_ast.typ, checked_right.Typed_ast.typ with
         | Ast.Ty_int, Ast.Ty_int -> ()
         | _ -> Stdlib.failwith "arithmetic requires integers");
        let desc =
          match expression with
          | Ast.Nd_mul _ -> Typed_ast.Nd_mul (checked_left, checked_right)
          | Ast.Nd_div _ -> Typed_ast.Nd_div (checked_left, checked_right)
          | _ -> Stdlib.failwith "unreachable"
        in
        {Typed_ast.typ = Ast.Ty_int; desc}
      | Ast.Nd_eq (left, right) | Ast.Nd_ne (left, right) | Ast.Nd_lt (left, right)
      | Ast.Nd_le (left, right) | Ast.Nd_gt (left, right) | Ast.Nd_ge (left, right) as expression ->
        let checked_left = check left in
        let checked_right = check right in
        if not (same_type checked_left.Typed_ast.typ checked_right.Typed_ast.typ) then
          Stdlib.failwith "comparison type mismatch";
        let desc =
          match expression with
          | Ast.Nd_eq _ -> Typed_ast.Nd_eq (checked_left, checked_right)
          | Ast.Nd_ne _ -> Typed_ast.Nd_ne (checked_left, checked_right)
          | Ast.Nd_lt _ -> Typed_ast.Nd_lt (checked_left, checked_right)
          | Ast.Nd_le _ -> Typed_ast.Nd_le (checked_left, checked_right)
          | Ast.Nd_gt _ -> Typed_ast.Nd_gt (checked_left, checked_right)
          | Ast.Nd_ge _ -> Typed_ast.Nd_ge (checked_left, checked_right)
          | _ -> Stdlib.failwith "unreachable"
        in
        {Typed_ast.typ = Ast.Ty_int; desc}
      | Ast.Nd_return expression ->
        let checked = check expression in
        if not (same_type function_def.return_type checked.Typed_ast.typ) then
          Stdlib.failwith "return type mismatch";
        {Typed_ast.typ = function_def.return_type; desc = Typed_ast.Nd_return checked}
      | Ast.Nd_if (condition, then_body, else_body) ->
        let checked_condition = check condition in
        let checked_then = check then_body in
        let checked_else = Option.map else_body ~f:check in
        { Typed_ast.typ = Ast.Ty_int
        ; desc = Typed_ast.Nd_if (checked_condition, checked_then, checked_else)
        }
      | Ast.Nd_while (condition, body) ->
        { Typed_ast.typ = Ast.Ty_int
        ; desc = Typed_ast.Nd_while (check condition, check body)
        }
      | Ast.Nd_for (init, condition, increment, body) ->
        { Typed_ast.typ = Ast.Ty_int
        ; desc =
            Typed_ast.Nd_for
              (Option.map init ~f:check, Option.map condition ~f:check
              , Option.map increment ~f:check, check body)
        }
      | Ast.Nd_block nodes ->
        { Typed_ast.typ = Ast.Ty_int
        ; desc = Typed_ast.Nd_block (List.map nodes ~f:check)
        }
    in
    let body = List.map function_def.body ~f:check in
    { Typed_ast.name = function_def.name
    ; params = function_def.params
    ; return_type = function_def.return_type
    ; locals = function_def.locals
    ; body
    ; num_vars = function_def.num_vars
    }
  in
  List.map functions ~f:check_function
