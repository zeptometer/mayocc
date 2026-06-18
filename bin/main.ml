open! Base
open! Stdio

let () =
  match Sys.get_argv () with
  | [| _; source |] -> (
    try print_string (Mayocc.compile source) with
    | Failure msg ->
      Stdlib.prerr_endline msg;
      Stdlib.exit 1)
  | _ ->
    Stdlib.prerr_endline "Usage: mayocc <expression>";
    Stdlib.exit 1
