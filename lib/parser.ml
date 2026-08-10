open! Base

type parse_result = {
  functions : Ast.function_def list;
}

let parse_function_body (tok : Tokenizer.token list ref) (params : string list) :
    Ast.function_def =
  let offsets = ref (Map.empty (module String)) in
  let next_offset = ref 8 in
  let num_vars = ref 0 in
  let declare_offset name =
    if Map.mem !offsets name then
      Stdlib.failwith (Printf.sprintf "duplicate variable: %s" name)
    else begin
      let offset = !next_offset in
      offsets := Map.set !offsets ~key:name ~data:offset;
      next_offset := offset + 8;
      num_vars := !num_vars + 1;
      offset
    end
  in
  let find_offset name =
    match Map.find !offsets name with
    | Some offset -> offset
    | None -> Stdlib.failwith (Printf.sprintf "undefined variable: %s" name)
  in
  List.iter params ~f:(fun name -> ignore (declare_offset name : int));
  let expect_ident () =
    match Tokenizer.consume_ident tok with
    | Some name -> name
    | None -> Stdlib.failwith "identifier expected"
  in
  let rec expr () = assign ()
  and assign () =
    let node = equality () in
    if Tokenizer.consume tok "=" then
      Ast.Nd_assign (node, assign ())
    else
      node
  and equality () =
    let rec loop node =
      if Tokenizer.consume tok "==" then loop (Ast.Nd_eq (node, relational ()))
      else if Tokenizer.consume tok "!=" then loop (Ast.Nd_ne (node, relational ()))
      else node
    in
    loop (relational ())
  and relational () =
    let rec loop node =
      if Tokenizer.consume tok "<" then loop (Ast.Nd_lt (node, add ()))
      else if Tokenizer.consume tok "<=" then loop (Ast.Nd_le (node, add ()))
      else if Tokenizer.consume tok ">" then loop (Ast.Nd_gt (node, add ()))
      else if Tokenizer.consume tok ">=" then loop (Ast.Nd_ge (node, add ()))
      else node
    in
    loop (add ())
  and add () =
    let rec loop node =
      if Tokenizer.consume tok "+" then loop (Ast.Nd_add (node, mul ()))
      else if Tokenizer.consume tok "-" then loop (Ast.Nd_sub (node, mul ()))
      else node
    in
    loop (mul ())
  and mul () =
    let rec loop node =
      if Tokenizer.consume tok "*" then loop (Ast.Nd_mul (node, unary ()))
      else if Tokenizer.consume tok "/" then loop (Ast.Nd_div (node, unary ()))
      else node
    in
    loop (unary ())
  and unary () =
    if Tokenizer.consume tok "+" then unary ()
    else if Tokenizer.consume tok "-" then Ast.Nd_sub (Ast.Nd_num 0, unary ())
    else if Tokenizer.consume tok "&" then Ast.Nd_addr (unary ())
    else if Tokenizer.consume tok "*" then Ast.Nd_deref (unary ())
    else primary ()
  and primary () =
    if Tokenizer.consume tok "(" then
      let node = expr () in
      Tokenizer.expect tok ")";
      node
    else
      match Tokenizer.consume_ident tok with
      | Some name ->
        if Tokenizer.consume tok "(" then begin
          let args =
            if Tokenizer.consume tok ")" then []
            else begin
              let rec loop args =
                let arg = expr () in
                if Tokenizer.consume tok "," then loop (arg :: args)
                else begin
                  Tokenizer.expect tok ")";
                  List.rev (arg :: args)
                end
              in
              loop []
            end
          in
          Ast.Nd_funcall (name, args)
        end else
          Ast.Nd_lvar (name, find_offset name)
      | None -> Ast.Nd_num (Tokenizer.expect_number tok)
  and stmt () =
    if Tokenizer.consume tok "{" then begin
      let nodes = ref [] in
      while not (Tokenizer.consume tok "}") do
        nodes := stmt () :: !nodes
      done;
      Ast.Nd_block (List.rev !nodes)
    end else if Tokenizer.consume_return tok then begin
      let node = Ast.Nd_return (expr ()) in
      Tokenizer.expect tok ";";
      node
    end else if Tokenizer.consume_if tok then begin
      Tokenizer.expect tok "(";
      let cond = expr () in
      Tokenizer.expect tok ")";
      let then_body = stmt () in
      let else_body = if Tokenizer.consume_else tok then Some (stmt ()) else None in
      Ast.Nd_if (cond, then_body, else_body)
    end else if Tokenizer.consume_while tok then begin
      Tokenizer.expect tok "(";
      let cond = expr () in
      Tokenizer.expect tok ")";
      Ast.Nd_while (cond, stmt ())
    end else if Tokenizer.consume_for tok then begin
      Tokenizer.expect tok "(";
      let init =
        if Tokenizer.consume tok ";" then None
        else begin
          let n = expr () in
          Tokenizer.expect tok ";";
          Some n
        end
      in
      let cond =
        if Tokenizer.consume tok ";" then None
        else begin
          let n = expr () in
          Tokenizer.expect tok ";";
          Some n
        end
      in
      let inc =
        if Tokenizer.consume tok ")" then None
        else begin
          let n = expr () in
          Tokenizer.expect tok ")";
          Some n
        end
      in
      Ast.Nd_for (init, cond, inc, stmt ())
    end else begin
      let node = assign () in
      Tokenizer.expect tok ";";
      node
    end
  in
  Tokenizer.expect tok "{";
  let rec declarations () =
    if Tokenizer.consume_int tok then begin
      let name = expect_ident () in
      Tokenizer.expect tok ";";
      ignore (declare_offset name : int);
      declarations ()
    end
  in
  declarations ();
  let nodes = ref [] in
  while not (Tokenizer.consume tok "}") do
    nodes := stmt () :: !nodes
  done;
  let body = List.rev !nodes in
  {name = ""; params; body; num_vars = !num_vars}

let parse_ident (tok : Tokenizer.token list ref) : string =
  match Tokenizer.consume_ident tok with
  | Some name -> name
  | None -> Stdlib.failwith "identifier expected"

let parse_params (tok : Tokenizer.token list ref) : string list =
  if Tokenizer.consume tok ")" then []
  else begin
    let rec loop params =
      if not (Tokenizer.consume_int tok) then Stdlib.failwith "int expected";
      let name = parse_ident tok in
      if Tokenizer.consume tok "," then loop (name :: params)
      else begin
        Tokenizer.expect tok ")";
        List.rev (name :: params)
      end
    in
    loop []
  end

let parse_function (tok : Tokenizer.token list ref) : Ast.function_def =
  if not (Tokenizer.consume_int tok) then Stdlib.failwith "int expected";
  let name = parse_ident tok in
  Tokenizer.expect tok "(";
  let params = parse_params tok in
  let function_def = parse_function_body tok params in
  {function_def with name}

let parse (tokens : Tokenizer.token list) : parse_result =
  let tok = ref tokens in
  let functions = ref [] in
  while not (Tokenizer.at_eof tok) do
    functions := parse_function tok :: !functions
  done;
  {functions = List.rev !functions}
