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
  | Nd_assign of node * node
  | Nd_return of node
