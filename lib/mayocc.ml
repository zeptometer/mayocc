open! Base

let format_error (input : string) (pos : int) (msg : string) : string =
  input ^ "\n" ^ String.init pos ~f:(fun _ -> ' ') ^ "^ " ^ msg

let compile (input : string) : string =
  let tokens =
    try Tokenizer.tokenize input with
    | Tokenizer.Error (pos, msg) -> Stdlib.failwith (format_error input pos msg)
  in
  let ast =
    try Parser.parse tokens with
    | Tokenizer.Error (pos, msg) -> Stdlib.failwith (format_error input pos msg)
  in
  let body = Codegen.gen ast in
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
