open! Base

type parse_result = {
  nodes : Ast.node list;
  num_vars : int;
}

let parse (tokens : Tokenizer.token list) : parse_result =
  let tok = ref tokens in
  let offsets = ref (Map.empty (module String)) in
  let next_offset = ref 8 in
  let num_vars = ref 0 in
  let alloc_offset name =
    match Map.find !offsets name with
    | Some offset -> offset
    | None ->
      let offset = !next_offset in
      offsets := Map.set !offsets ~key:name ~data:offset;
      next_offset := offset + 8;
      num_vars := !num_vars + 1;
      offset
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
          Ast.Nd_lvar (name, alloc_offset name)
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
  let nodes = ref [] in
  while not (Tokenizer.at_eof tok) do
    nodes := stmt () :: !nodes
  done;
  { nodes = List.rev !nodes; num_vars = !num_vars }
