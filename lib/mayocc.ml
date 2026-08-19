open! Base

let format_error (input : string) (pos : int) (msg : string) : string =
  input ^ "\n" ^ String.init pos ~f:(fun _ -> ' ') ^ "^ " ^ msg
;;

let compile (input : string) : string =
  let tokens =
    try Tokenizer.tokenize input with
    | Tokenizer.Error (pos, msg) -> Stdlib.failwith (format_error input pos msg)
  in
  let { Parser.functions; globals; strings } =
    try Parser.parse tokens with
    | Tokenizer.Error (pos, msg) -> Stdlib.failwith (format_error input pos msg)
  in
  let typed_functions = Typecheck.typecheck globals functions in
  let body = Codegen.codegen strings globals typed_functions in
  String.concat
    ~sep:"\n"
    ([ ".intel_syntax noprefix"; ".globl main"; "" ]
     @ body
     @ [ ".section .note.GNU-stack,\"\",@progbits"; "" ])
;;
