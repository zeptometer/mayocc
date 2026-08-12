open! Base

type typ =
  | Ty_int
  | Ty_ptr of typ

let rec equal left right =
  match left, right with
  | Ty_int, Ty_int -> true
  | Ty_ptr left, Ty_ptr right -> equal left right
  | _ -> false
;;

let size_of = function
  | Ty_int -> 4
  | Ty_ptr _ -> 8
;;
