open! Base

type typ =
  | Ty_int
  | Ty_char
  | Ty_ptr of typ
  | Ty_array of typ * int

let rec equal left right =
  match left, right with
  | Ty_int, Ty_int -> true
  | Ty_char, Ty_char -> true
  | Ty_ptr left, Ty_ptr right -> equal left right
  | Ty_array (left_type, left_length), Ty_array (right_type, right_length) ->
    Int.(left_length = right_length) && equal left_type right_type
  | _ -> false
;;

let rec size_of = function
  | Ty_int -> 4
  | Ty_char -> 1
  | Ty_ptr _ -> 8
  | Ty_array (element_type, length) -> size_of element_type * length
;;

let is_integer = function
  | Ty_int | Ty_char -> true
  | Ty_ptr _ | Ty_array _ -> false
;;
