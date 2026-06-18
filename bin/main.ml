open! Base
open! Stdio

let () =
  match Sys.get_argv () with
  | [| _; source |] -> (
    match Int.of_string source with
    | n -> print_string (Mayocc.compile n)
    | exception _ ->
      Stdlib.prerr_endline "Error: invalid number";
      Stdlib.exit 1)
  | _ ->
    Stdlib.prerr_endline "Usage: mayocc <number>";
    Stdlib.exit 1
