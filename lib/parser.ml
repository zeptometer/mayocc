open! Base

type parse_result =
  { functions : Ast.function_def list
  ; globals : Ast.global list
  ; strings : Ast.string_literal list
  }

type string_pool =
  { next : int ref
  ; literals : Ast.string_literal list ref
  }

let add_string_to_pool (pool : string_pool) (value : string) : Ast.expr =
  let label = Printf.sprintf ".L.str%d" !(pool.next) in
  pool.next := !(pool.next) + 1;
  pool.literals := { Ast.label; value } :: !(pool.literals);
  Ast.Nd_string { label; length = String.length value + 1 }
;;

let parse_type (tok : Tokenizer.token list ref) : Type.typ =
  let base_type =
    if Tokenizer.consume_int tok
    then Type.Ty_int
    else if Tokenizer.consume_char tok
    then Type.Ty_char
    else Stdlib.failwith "type expected"
  in
  let rec pointers typ =
    if Tokenizer.consume tok "*" then pointers (Type.Ty_ptr typ) else typ
  in
  pointers base_type
;;

let parse_function_body
      (tok : Tokenizer.token list ref)
      (params : (string * Type.typ) list)
      (return_type : Type.typ)
      (globals : (string, Type.typ, String.comparator_witness) Map.t)
      (string_pool : string_pool)
  : Ast.function_def
  =
  let offsets = ref (Map.empty (module String)) in
  let next_offset = ref 8 in
  let num_vars = ref 0 in
  let locals = ref [] in
  let declare_offset name typ =
    if Map.mem !offsets name
    then Stdlib.failwith (Printf.sprintf "duplicate variable: %s" name)
    else (
      let offset = !next_offset + Type.size_of typ in
      offsets := Map.set !offsets ~key:name ~data:(offset, typ);
      next_offset := offset;
      num_vars := !num_vars + 1;
      offset)
  in
  List.iter params ~f:(fun (name, typ) -> ignore (declare_offset name typ : int));
  let expect_ident () =
    match Tokenizer.consume_ident tok with
    | Some name -> name
    | None -> Stdlib.failwith "identifier expected"
  in
  let rec expr () = assign ()
  and assign () =
    let node = equality () in
    if Tokenizer.consume tok "="
    then Ast.Nd_assign { lhs = node; rhs = assign () }
    else node
  and equality () =
    let rec loop node =
      if Tokenizer.consume tok "=="
      then loop (Ast.Nd_eq { left = node; right = relational () })
      else if Tokenizer.consume tok "!="
      then loop (Ast.Nd_ne { left = node; right = relational () })
      else node
    in
    loop (relational ())
  and relational () =
    let rec loop node =
      if Tokenizer.consume tok "<"
      then loop (Ast.Nd_lt { left = node; right = add () })
      else if Tokenizer.consume tok "<="
      then loop (Ast.Nd_le { left = node; right = add () })
      else if Tokenizer.consume tok ">"
      then loop (Ast.Nd_gt { left = node; right = add () })
      else if Tokenizer.consume tok ">="
      then loop (Ast.Nd_ge { left = node; right = add () })
      else node
    in
    loop (add ())
  and add () =
    let rec loop node =
      if Tokenizer.consume tok "+"
      then loop (Ast.Nd_add { left = node; right = mul () })
      else if Tokenizer.consume tok "-"
      then loop (Ast.Nd_sub { left = node; right = mul () })
      else node
    in
    loop (mul ())
  and mul () =
    let rec loop node =
      if Tokenizer.consume tok "*"
      then loop (Ast.Nd_mul { left = node; right = unary () })
      else if Tokenizer.consume tok "/"
      then loop (Ast.Nd_div { left = node; right = unary () })
      else node
    in
    loop (unary ())
  and unary () =
    if Tokenizer.consume tok "+"
    then unary ()
    else if Tokenizer.consume tok "-"
    then Ast.Nd_sub { left = Ast.Nd_num { value = 0 }; right = unary () }
    else if Tokenizer.consume tok "&"
    then Ast.Nd_addr { operand = unary () }
    else if Tokenizer.consume tok "*"
    then Ast.Nd_deref { operand = unary () }
    else if Tokenizer.consume_sizeof tok
    then Ast.Nd_sizeof { operand = unary () }
    else primary ()
  and primary () =
    let base =
      if Tokenizer.consume tok "("
      then (
        let node = expr () in
        Tokenizer.expect tok ")";
        node)
      else (
        match Tokenizer.consume_string tok with
        | Some value -> add_string_to_pool string_pool value
        | None ->
          (match Tokenizer.consume_ident tok with
           | Some name ->
             if Tokenizer.consume tok "("
             then (
               let args =
                 if Tokenizer.consume tok ")"
                 then []
                 else (
                   let rec loop args =
                     let arg = expr () in
                     if Tokenizer.consume tok ","
                     then loop (arg :: args)
                     else (
                       Tokenizer.expect tok ")";
                       List.rev (arg :: args))
                   in
                   loop [])
               in
               Ast.Nd_funcall { name; args })
             else (
               match Map.find !offsets name with
               | Some (offset, _) -> Ast.Nd_lvar { name; offset }
               | None ->
                 (match Map.find globals name with
                  | Some _ -> Ast.Nd_gvar { name }
                  | None -> Stdlib.failwith (Printf.sprintf "undefined variable: %s" name)))
           | None -> Ast.Nd_num { value = Tokenizer.expect_number tok }))
    in
    let rec indexes node =
      if Tokenizer.consume tok "["
      then (
        let index = expr () in
        Tokenizer.expect tok "]";
        indexes (Ast.Nd_deref { operand = Ast.Nd_add { left = node; right = index } }))
      else node
    in
    indexes base
  and stmt () =
    if Tokenizer.consume tok "{"
    then (
      let nodes = ref [] in
      while not (Tokenizer.consume tok "}") do
        nodes := stmt () :: !nodes
      done;
      Ast.Stmt_block { statements = List.rev !nodes })
    else if Tokenizer.consume_return tok
    then (
      let expression = expr () in
      Tokenizer.expect tok ";";
      Ast.Stmt_return { expr = expression })
    else if Tokenizer.consume_if tok
    then (
      Tokenizer.expect tok "(";
      let cond = expr () in
      Tokenizer.expect tok ")";
      let then_body = stmt () in
      let else_body = if Tokenizer.consume_else tok then Some (stmt ()) else None in
      Ast.Stmt_if { condition = cond; then_branch = then_body; else_branch = else_body })
    else if Tokenizer.consume_while tok
    then (
      Tokenizer.expect tok "(";
      let cond = expr () in
      Tokenizer.expect tok ")";
      Ast.Stmt_while { condition = cond; body = stmt () })
    else if Tokenizer.consume_for tok
    then (
      Tokenizer.expect tok "(";
      let init =
        if Tokenizer.consume tok ";"
        then None
        else (
          let n = expr () in
          Tokenizer.expect tok ";";
          Some n)
      in
      let cond =
        if Tokenizer.consume tok ";"
        then None
        else (
          let n = expr () in
          Tokenizer.expect tok ";";
          Some n)
      in
      let inc =
        if Tokenizer.consume tok ")"
        then None
        else (
          let n = expr () in
          Tokenizer.expect tok ")";
          Some n)
      in
      Ast.Stmt_for { init; condition = cond; increment = inc; body = stmt () })
    else (
      let node = assign () in
      Tokenizer.expect tok ";";
      Ast.Stmt_expr { expr = node })
  in
  Tokenizer.expect tok "{";
  let rec declarations () =
    if
      match !tok with
      | Tokenizer.Tok_int _ :: _ | Tokenizer.Tok_char _ :: _ -> true
      | _ -> false
    then (
      let typ = parse_type tok in
      let name = expect_ident () in
      let rec arrays typ =
        if Tokenizer.consume tok "["
        then (
          let length = Tokenizer.expect_number tok in
          Tokenizer.expect tok "]";
          arrays (Type.Ty_array (typ, length)))
        else typ
      in
      let typ = arrays typ in
      Tokenizer.expect tok ";";
      ignore (declare_offset name typ : int);
      locals := (name, typ) :: !locals;
      declarations ())
  in
  declarations ();
  let nodes = ref [] in
  while not (Tokenizer.consume tok "}") do
    nodes := stmt () :: !nodes
  done;
  let body = List.rev !nodes in
  let stack_size = (!next_offset + 7) / 8 * 8 in
  { name = ""
  ; params
  ; return_type
  ; locals = List.rev !locals
  ; body
  ; num_vars = !num_vars
  ; stack_size
  }
;;

let parse_ident (tok : Tokenizer.token list ref) : string =
  match Tokenizer.consume_ident tok with
  | Some name -> name
  | None -> Stdlib.failwith "identifier expected"
;;

let parse_params (tok : Tokenizer.token list ref) : (string * Type.typ) list =
  if Tokenizer.consume tok ")"
  then []
  else (
    let rec loop params =
      let typ = parse_type tok in
      let name = parse_ident tok in
      if Tokenizer.consume tok ","
      then loop ((name, typ) :: params)
      else (
        Tokenizer.expect tok ")";
        List.rev ((name, typ) :: params))
    in
    loop [])
;;

let parse_function
      (tok : Tokenizer.token list ref)
      (globals : (string, Type.typ, String.comparator_witness) Map.t)
      (string_pool : string_pool)
  : Ast.function_def
  =
  let return_type = parse_type tok in
  let name = parse_ident tok in
  Tokenizer.expect tok "(";
  let params = parse_params tok in
  let function_def = parse_function_body tok params return_type globals string_pool in
  { function_def with name }
;;

let parse (tokens : Tokenizer.token list) : parse_result =
  let tok = ref tokens in
  let functions = ref [] in
  let globals = ref (Map.empty (module String)) in
  let global_list = ref [] in
  let string_pool = { next = ref 0; literals = ref [] } in
  let parse_global typ name =
    let rec arrays typ =
      if Tokenizer.consume tok "["
      then (
        let length = Tokenizer.expect_number tok in
        Tokenizer.expect tok "]";
        arrays (Type.Ty_array (typ, length)))
      else typ
    in
    let typ = arrays typ in
    Tokenizer.expect tok ";";
    if Map.mem !globals name
    then Stdlib.failwith (Printf.sprintf "duplicate global: %s" name);
    globals := Map.set !globals ~key:name ~data:typ;
    global_list := (name, typ) :: !global_list
  in
  while not (Tokenizer.at_eof tok) do
    let return_type = parse_type tok in
    let name = parse_ident tok in
    if Tokenizer.consume tok "("
    then (
      let params = parse_params tok in
      let function_def =
        parse_function_body tok params return_type !globals string_pool
      in
      functions := { function_def with name } :: !functions)
    else parse_global return_type name
  done;
  { functions = List.rev !functions
  ; globals = List.rev !global_list
  ; strings = List.rev !(string_pool.literals)
  }
;;
