open! Base

let parse (tokens : Tokenizer.token list) : Ast.node =
  let tok = ref tokens in
  let rec expr () = equality ()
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
      Ast.Nd_num (Tokenizer.expect_number tok)
  in
  expr ()
