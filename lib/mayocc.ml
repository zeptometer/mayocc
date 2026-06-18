open! Base
open! Stdio

(* ------------------------------------------------------------------ *)
(*  Tokenizer                                                         *)
(* ------------------------------------------------------------------ *)

type token =
  | Tok_reserved of string * int
  | Tok_num of int * int
  | Tok_eof of int

exception Error of int * string

let tokenize (input : string) : token list =
  let len = String.length input in
  let rec go pos tokens =
    if pos >= len then List.rev (Tok_eof len :: tokens)
    else
      let c = input.[pos] in
      if Char.is_whitespace c then go (pos + 1) tokens
      else if String.mem "+-*/()" c then
        go (pos + 1) (Tok_reserved (Char.to_string c, pos) :: tokens)
      else if String.mem "<>!=" c then
        if pos + 1 < len && Char.(input.[pos + 1] = '=') then
          let op = String.sub input ~pos ~len:2 in
          go (pos + 2) (Tok_reserved (op, pos) :: tokens)
        else if Char.(c = '!' || c = '=') then
          raise (Error (pos, Printf.sprintf "unexpected character: '%c'" c))
        else
          go (pos + 1) (Tok_reserved (Char.to_string c, pos) :: tokens)
      else if Char.is_digit c then
        let start = pos in
        let rec scan p =
          if p < len && Char.is_digit input.[p] then scan (p + 1) else p
        in
        let end_ = scan (pos + 1) in
        let n = Int.of_string (String.sub input ~pos:start ~len:(end_ - start)) in
        go end_ (Tok_num (n, start) :: tokens)
      else
        raise (Error (pos, Printf.sprintf "unexpected character: '%c'" c))
  in
  go 0 []

let consume (tok : token list ref) (op : string) : bool =
  match !tok with
  | Tok_reserved (s, _) :: rest when String.(s = op) -> tok := rest; true
  | _ -> false

let expect (tok : token list ref) (op : string) : unit =
  if not (consume tok op) then
    match !tok with
    | Tok_reserved (_, pos) :: _ ->
      raise (Error (pos, Printf.sprintf "'%s' expected" op))
    | _ ->
      let pos = match !tok with Tok_eof len :: _ -> len | _ -> 0 in
      raise (Error (pos, Printf.sprintf "'%s' expected" op))

let expect_number (tok : token list ref) : int =
  match !tok with
  | Tok_num (n, _) :: rest -> tok := rest; n
  | Tok_reserved (_, pos) :: _ -> raise (Error (pos, "number expected"))
  | Tok_eof len :: _ -> raise (Error (len, "number expected"))
  | [] -> raise (Error (0, "number expected"))

(* ------------------------------------------------------------------ *)
(*  AST / Parser                                                      *)
(* ------------------------------------------------------------------ *)

type node =
  | Nd_num of int
  | Nd_add of node * node
  | Nd_sub of node * node
  | Nd_mul of node * node
  | Nd_div of node * node
  | Nd_eq of node * node
  | Nd_ne of node * node
  | Nd_lt of node * node
  | Nd_le of node * node
  | Nd_gt of node * node
  | Nd_ge of node * node

let parse (tokens : token list) : node =
  let tok = ref tokens in
  let rec expr () = equality ()
  and equality () =
    let rec loop node =
      if consume tok "==" then loop (Nd_eq (node, relational ()))
      else if consume tok "!=" then loop (Nd_ne (node, relational ()))
      else node
    in
    loop (relational ())
  and relational () =
    let rec loop node =
      if consume tok "<" then loop (Nd_lt (node, add ()))
      else if consume tok "<=" then loop (Nd_le (node, add ()))
      else if consume tok ">" then loop (Nd_gt (node, add ()))
      else if consume tok ">=" then loop (Nd_ge (node, add ()))
      else node
    in
    loop (add ())
  and add () =
    let rec loop node =
      if consume tok "+" then loop (Nd_add (node, mul ()))
      else if consume tok "-" then loop (Nd_sub (node, mul ()))
      else node
    in
    loop (mul ())
  and mul () =
    let rec loop node =
      if consume tok "*" then loop (Nd_mul (node, unary ()))
      else if consume tok "/" then loop (Nd_div (node, unary ()))
      else node
    in
    loop (unary ())
  and unary () =
    if consume tok "+" then unary ()
    else if consume tok "-" then Nd_sub (Nd_num 0, unary ())
    else primary ()
  and primary () =
    if consume tok "(" then
      let node = expr () in
      expect tok ")";
      node
    else
      Nd_num (expect_number tok)
  in
  expr ()

(* ------------------------------------------------------------------ *)
(*  Code generator                                                    *)
(* ------------------------------------------------------------------ *)

let cmp_gen (cc : string) : string list =
  [ "        pop rdi"
  ; "        pop rax"
  ; "        cmp rax, rdi"
  ; Printf.sprintf "        set%s al" cc
  ; "        movzb rax, al"
  ; "        push rax"
  ]

let rec gen = function
  | Nd_num n ->
    [Printf.sprintf "        push %d" n]
  | Nd_add (l, r) ->
    gen l @ gen r
    @ [ "        pop rdi"; "        pop rax"; "        add rax, rdi"; "        push rax" ]
  | Nd_sub (l, r) ->
    gen l @ gen r
    @ [ "        pop rdi"; "        pop rax"; "        sub rax, rdi"; "        push rax" ]
  | Nd_mul (l, r) ->
    gen l @ gen r
    @ [ "        pop rdi"; "        pop rax"; "        imul rax, rdi"; "        push rax" ]
  | Nd_div (l, r) ->
    gen l @ gen r
    @ [ "        pop rdi"; "        pop rax"; "        cqo"; "        idiv rdi"; "        push rax" ]
  | Nd_eq (l, r) -> gen l @ gen r @ cmp_gen "e"
  | Nd_ne (l, r) -> gen l @ gen r @ cmp_gen "ne"
  | Nd_lt (l, r) -> gen l @ gen r @ cmp_gen "l"
  | Nd_le (l, r) -> gen l @ gen r @ cmp_gen "le"
  | Nd_gt (l, r) -> gen l @ gen r @ cmp_gen "g"
  | Nd_ge (l, r) -> gen l @ gen r @ cmp_gen "ge"

(* ------------------------------------------------------------------ *)
(*  Pipeline                                                          *)
(* ------------------------------------------------------------------ *)

let format_error (input : string) (pos : int) (msg : string) : string =
  input ^ "\n" ^ String.init pos ~f:(fun _ -> ' ') ^ "^ " ^ msg

let compile (input : string) : string =
  let tokens =
    try tokenize input with
    | Error (pos, msg) -> Stdlib.failwith (format_error input pos msg)
  in
  let ast =
    try parse tokens with
    | Error (pos, msg) -> Stdlib.failwith (format_error input pos msg)
  in
  let body = gen ast in
  String.concat ~sep:"\n"
    (List.concat
       [ [ ".intel_syntax noprefix"
         ; ".globl main"
         ; ""
         ; "main:" ]
       ; body
       ; [ "        pop rax"
         ; "        ret"
         ; ".section .note.GNU-stack,\"\",@progbits"
         ; "" ]
       ])
