type typ =
  | Ty_int
  | Ty_ptr of typ

type node =
  | Nd_num of int
  | Nd_add of node * node
  | Nd_sub of node * node
  | Nd_mul of node * node
  | Nd_div of node * node
  | Nd_eq of node * node
  | Nd_ne of node * node
  | Nd_lt of node * node
  | Nd_le of node * node
  | Nd_gt of node * node
  | Nd_ge of node * node
  | Nd_lvar of string * int
  | Nd_addr of node
  | Nd_deref of node
  | Nd_funcall of string * node list
  | Nd_assign of node * node
  | Nd_return of node
  | Nd_if of node * node * node option
  | Nd_while of node * node
  | Nd_for of node option * node option * node option * node
  | Nd_block of node list

type function_def = {
  name : string;
  params : (string * typ) list;
  return_type : typ;
  locals : (string * typ) list;
  body : node list;
  num_vars : int;
}
