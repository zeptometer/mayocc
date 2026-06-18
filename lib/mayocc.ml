open! Base
open! Stdio

(* ------------------------------------------------------------------ *)
(*  Tokenizer                                                         *)
(* ------------------------------------------------------------------ *)

type token =
  | Tok_reserved of char * int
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
      else if Char.(c = '+' || c = '-' || c = '*' || c = '/' || c = '(' || c = ')') then
        go (pos + 1) (Tok_reserved (c, pos) :: tokens)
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

let consume (tok : token list ref) (op : char) : bool =
  match !tok with
  | Tok_reserved (c, _) :: rest when Char.(c = op) -> tok := rest; true
  | _ -> false

let expect (tok : token list ref) (op : char) : unit =
  if not (consume tok op) then
    match !tok with
    | Tok_reserved (_, pos) :: _ ->
      raise (Error (pos, Printf.sprintf "'%c' expected" op))
    | _ ->
      let pos = match !tok with Tok_eof len :: _ -> len | _ -> 0 in
      raise (Error (pos, Printf.sprintf "'%c' expected" op))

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

let parse (tokens : token list) : node =
  let tok = ref tokens in
  let rec expr () =
    let rec loop node =
      if consume tok '+' then loop (Nd_add (node, mul ()))
      else if consume tok '-' then loop (Nd_sub (node, mul ()))
      else node
    in
    loop (mul ())
  and mul () =
    let rec loop node =
      if consume tok '*' then loop (Nd_mul (node, unary ()))
      else if consume tok '/' then loop (Nd_div (node, unary ()))
      else node
    in
    loop (unary ())
  and unary () =
    if consume tok '+' then unary ()
    else if consume tok '-' then Nd_sub (Nd_num 0, unary ())
    else primary ()
  and primary () =
    if consume tok '(' then
      let node = expr () in
      expect tok ')';
      node
    else
      Nd_num (expect_number tok)
  in
  expr ()

(* ------------------------------------------------------------------ *)
(*  Code generator                                                    *)
(* ------------------------------------------------------------------ *)

let rec gen = function
  | Nd_num n ->
    [Printf.sprintf "        push %d" n]
  | Nd_add (l, r) ->
    gen l @ gen r
    @ [ "        pop rdi"
      ; "        pop rax"
      ; "        add rax, rdi"
      ; "        push rax"
      ]
  | Nd_sub (l, r) ->
    gen l @ gen r
    @ [ "        pop rdi"
      ; "        pop rax"
      ; "        sub rax, rdi"
      ; "        push rax"
      ]
  | Nd_mul (l, r) ->
    gen l @ gen r
    @ [ "        pop rdi"
      ; "        pop rax"
      ; "        imul rax, rdi"
      ; "        push rax"
      ]
  | Nd_div (l, r) ->
    gen l @ gen r
    @ [ "        pop rdi"
      ; "        pop rax"
      ; "        cqo"
      ; "        idiv rdi"
      ; "        push rax"
      ]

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
       [ [ ".intel_syntax noprefix"; ".globl main"; ""; "main:" ]
       ; body
       ; [ "        pop rax"; "        ret"; "" ]
       ])
