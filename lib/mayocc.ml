open! Base
open! Stdio

type token =
  | Tok_reserved of char * int
  | Tok_num of int * int
  | Tok_eof

let tokenize (input : string) : token list =
  let len = String.length input in
  let error_at pos msg =
    Stdlib.failwith
      (input ^ "\n" ^ String.init pos ~f:(fun _ -> ' ') ^ "^ " ^ msg)
  in
  let rec go pos tokens =
    if pos >= len then List.rev (Tok_eof :: tokens)
    else
      let c = input.[pos] in
      if Char.is_whitespace c then go (pos + 1) tokens
      else if Char.(c = '+' || c = '-') then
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
        error_at pos (Printf.sprintf "unexpected character: '%c'" c)
  in
  go 0 []

let compile (input : string) : string =
  let tok = ref (tokenize input) in
  let error_at pos msg =
    Stdlib.failwith
      (input ^ "\n" ^ String.init pos ~f:(fun _ -> ' ') ^ "^ " ^ msg)
  in
  let consume op =
    match !tok with
    | Tok_reserved (c, _) :: rest when Char.(c = op) -> tok := rest; true
    | _ -> false
  in
  let expect op =
    if not (consume op) then
      match !tok with
      | Tok_reserved (_, pos) :: _ ->
        error_at pos (Printf.sprintf "'%c' expected" op)
      | Tok_eof :: _ ->
        error_at (String.length input) (Printf.sprintf "'%c' expected" op)
      | _ ->
        error_at (String.length input) (Printf.sprintf "'%c' expected" op)
  in
  let expect_number () =
    match !tok with
    | Tok_num (n, _) :: rest -> tok := rest; n
    | Tok_reserved (_, pos) :: _ -> error_at pos "number expected"
    | Tok_eof :: _ -> error_at (String.length input) "number expected"
    | _ -> error_at (String.length input) "number expected"
  in
  let at_eof () =
    match !tok with
    | Tok_eof :: _ -> true
    | _ -> false
  in
  let first = expect_number () in
  let body = ref [] in
  let emit line = body := line :: !body in
  emit (Printf.sprintf "        mov rax, %d" first);
  while not (at_eof ()) do
    if consume '+' then
      emit (Printf.sprintf "        add rax, %d" (expect_number ()))
    else (
      expect '-';
      emit (Printf.sprintf "        sub rax, %d" (expect_number ()))
    )
  done;
  emit "        ret";
  String.concat ~sep:"\n"
    (List.concat
       [ [ ".intel_syntax noprefix"; ".globl main"; ""; "main:" ]
       ; List.rev !body
       ; [""]
       ])
