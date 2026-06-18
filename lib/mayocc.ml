open! Base
open! Stdio

let greet = "Hello from mayocc"
let%test "greet returns expected" = String.(greet = "Hello from mayocc")
