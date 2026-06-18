open! Base
open! Stdio

let compile (n : int) : string =
  String.concat ~sep:"\n"
    [ ".intel_syntax noprefix"
    ; ".globl main"
    ; ""
    ; "main:"
    ; Printf.sprintf "        mov rax, %d" n
    ; "        ret"
    ; ""
    ]

let%test "compile 0" =
  String.equal
    (compile 0)
    ".intel_syntax noprefix\n.globl main\n\nmain:\n        mov rax, 0\n        ret\n"

let%test "compile 42" =
  String.equal
    (compile 42)
    ".intel_syntax noprefix\n.globl main\n\nmain:\n        mov rax, 42\n        ret\n"

let%test "compile -5" =
  String.equal
    (compile (-5))
    ".intel_syntax noprefix\n.globl main\n\nmain:\n        mov rax, -5\n        ret\n"
