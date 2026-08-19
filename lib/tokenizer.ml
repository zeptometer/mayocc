open! Base

type token =
  | Tok_reserved of string * int
  | Tok_ident of string * int
  | Tok_num of int * int
  | Tok_string of string * int
  | Tok_return of int
  | Tok_if of int
  | Tok_else of int
  | Tok_while of int
  | Tok_for of int
  | Tok_int of int
  | Tok_char of int
  | Tok_sizeof of int
  | Tok_eof of int

exception Error of int * string

let tokenize (input : string) : token list =
  let len = String.length input in
  let rec go pos tokens =
    if pos >= len
    then List.rev (Tok_eof len :: tokens)
    else (
      let c = input.[pos] in
      if Char.is_whitespace c
      then go (pos + 1) tokens
      else if Char.(c = '"')
      then (
        let start = pos in
        let rec scan p =
          if p >= len
          then raise (Error (start, "unterminated string literal"))
          else if Char.(input.[p] = '"')
          then p
          else scan (p + 1)
        in
        let end_ = scan (pos + 1) in
        let value = String.sub input ~pos:(pos + 1) ~len:(end_ - pos - 1) in
        go (end_ + 1) (Tok_string (value, start) :: tokens))
      else if Char.(c = '/') && pos + 1 < len && Char.(input.[pos + 1] = '/')
      then (
        let rec skip_line p =
          if p >= len || Char.(input.[p] = '\n') then p else skip_line (p + 1)
        in
        go (skip_line (pos + 2)) tokens)
      else if Char.(c = '/') && pos + 1 < len && Char.(input.[pos + 1] = '*')
      then (
        let rec find_end p =
          if p + 1 >= len
          then raise (Error (pos, "unterminated block comment"))
          else if Char.(input.[p] = '*' && input.[p + 1] = '/')
          then p + 2
          else find_end (p + 1)
        in
        go (find_end (pos + 2)) tokens)
      else if String.mem "+-*/();{},&[]" c
      then go (pos + 1) (Tok_reserved (Char.to_string c, pos) :: tokens)
      else if String.mem "<>!=" c
      then
        if pos + 1 < len && Char.(input.[pos + 1] = '=')
        then (
          let op = String.sub input ~pos ~len:2 in
          go (pos + 2) (Tok_reserved (op, pos) :: tokens))
        else if Char.(c = '!')
        then raise (Error (pos, "unexpected character: '!'"))
        else go (pos + 1) (Tok_reserved (Char.to_string c, pos) :: tokens)
      else if Char.is_lowercase c
      then (
        let start = pos in
        let rec scan p =
          if p < len && (Char.is_lowercase input.[p] || Char.is_digit input.[p])
          then scan (p + 1)
          else p
        in
        let end_ = scan (pos + 1) in
        let name = String.sub input ~pos:start ~len:(end_ - start) in
        let token =
          if String.(name = "return")
          then Tok_return start
          else if String.(name = "if")
          then Tok_if start
          else if String.(name = "else")
          then Tok_else start
          else if String.(name = "while")
          then Tok_while start
          else if String.(name = "for")
          then Tok_for start
          else if String.(name = "int")
          then Tok_int start
          else if String.(name = "char")
          then Tok_char start
          else if String.(name = "sizeof")
          then Tok_sizeof start
          else Tok_ident (name, start)
        in
        go end_ (token :: tokens))
      else if Char.is_digit c
      then (
        let start = pos in
        let rec scan p = if p < len && Char.is_digit input.[p] then scan (p + 1) else p in
        let end_ = scan (pos + 1) in
        let n = Int.of_string (String.sub input ~pos:start ~len:(end_ - start)) in
        go end_ (Tok_num (n, start) :: tokens))
      else raise (Error (pos, Printf.sprintf "unexpected character: '%c'" c)))
  in
  go 0 []
;;

let consume (tok : token list ref) (op : string) : bool =
  match !tok with
  | Tok_reserved (s, _) :: rest when String.(s = op) ->
    tok := rest;
    true
  | _ -> false
;;

let expect (tok : token list ref) (op : string) : unit =
  if not (consume tok op)
  then (
    match !tok with
    | Tok_reserved (_, pos) :: _ -> raise (Error (pos, Printf.sprintf "'%s' expected" op))
    | _ ->
      let pos =
        match !tok with
        | Tok_eof len :: _ -> len
        | _ -> 0
      in
      raise (Error (pos, Printf.sprintf "'%s' expected" op)))
;;

let expect_number (tok : token list ref) : int =
  match !tok with
  | Tok_num (n, _) :: rest ->
    tok := rest;
    n
  | Tok_string (_, pos) :: _ -> raise (Error (pos, "number expected"))
  | Tok_return pos :: _ -> raise (Error (pos, "number expected"))
  | Tok_if pos :: _ -> raise (Error (pos, "number expected"))
  | Tok_else pos :: _ -> raise (Error (pos, "number expected"))
  | Tok_while pos :: _ -> raise (Error (pos, "number expected"))
  | Tok_for pos :: _ -> raise (Error (pos, "number expected"))
  | Tok_int pos :: _ -> raise (Error (pos, "number expected"))
  | Tok_char pos :: _ -> raise (Error (pos, "number expected"))
  | Tok_sizeof pos :: _ -> raise (Error (pos, "number expected"))
  | Tok_ident (_, pos) :: _ -> raise (Error (pos, "number expected"))
  | Tok_reserved (_, pos) :: _ -> raise (Error (pos, "number expected"))
  | Tok_eof len :: _ -> raise (Error (len, "number expected"))
  | [] -> raise (Error (0, "number expected"))
;;

let consume_ident (tok : token list ref) : string option =
  match !tok with
  | Tok_ident (name, _) :: rest ->
    tok := rest;
    Some name
  | _ -> None
;;

let consume_string (tok : token list ref) : string option =
  match !tok with
  | Tok_string (value, _) :: rest ->
    tok := rest;
    Some value
  | _ -> None
;;

let consume_return (tok : token list ref) : bool =
  match !tok with
  | Tok_return _ :: rest ->
    tok := rest;
    true
  | _ -> false
;;

let consume_if (tok : token list ref) : bool =
  match !tok with
  | Tok_if _ :: rest ->
    tok := rest;
    true
  | _ -> false
;;

let consume_else (tok : token list ref) : bool =
  match !tok with
  | Tok_else _ :: rest ->
    tok := rest;
    true
  | _ -> false
;;

let consume_while (tok : token list ref) : bool =
  match !tok with
  | Tok_while _ :: rest ->
    tok := rest;
    true
  | _ -> false
;;

let consume_for (tok : token list ref) : bool =
  match !tok with
  | Tok_for _ :: rest ->
    tok := rest;
    true
  | _ -> false
;;

let consume_int (tok : token list ref) : bool =
  match !tok with
  | Tok_int _ :: rest ->
    tok := rest;
    true
  | _ -> false
;;

let consume_char (tok : token list ref) : bool =
  match !tok with
  | Tok_char _ :: rest ->
    tok := rest;
    true
  | _ -> false
;;

let consume_sizeof (tok : token list ref) : bool =
  match !tok with
  | Tok_sizeof _ :: rest ->
    tok := rest;
    true
  | _ -> false
;;

let at_eof (tok : token list ref) : bool =
  match !tok with
  | Tok_eof _ :: _ -> true
  | _ -> false
;;
