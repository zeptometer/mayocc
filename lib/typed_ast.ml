open! Base

type expr =
  | Nd_num of
      { typ : Type.typ
      ; value : int
      }
  | Nd_string of
      { typ : Type.typ
      ; label : string
      }
  | Nd_cast of
      { typ : Type.typ
      ; operand : expr
      }
  | Nd_add of
      { typ : Type.typ
      ; left : expr
      ; right : expr
      }
  | Nd_sub of
      { typ : Type.typ
      ; left : expr
      ; right : expr
      }
  | Nd_mul of
      { typ : Type.typ
      ; left : expr
      ; right : expr
      }
  | Nd_div of
      { typ : Type.typ
      ; left : expr
      ; right : expr
      }
  | Nd_eq of
      { typ : Type.typ
      ; left : expr
      ; right : expr
      }
  | Nd_ne of
      { typ : Type.typ
      ; left : expr
      ; right : expr
      }
  | Nd_lt of
      { typ : Type.typ
      ; left : expr
      ; right : expr
      }
  | Nd_le of
      { typ : Type.typ
      ; left : expr
      ; right : expr
      }
  | Nd_gt of
      { typ : Type.typ
      ; left : expr
      ; right : expr
      }
  | Nd_ge of
      { typ : Type.typ
      ; left : expr
      ; right : expr
      }
  | Nd_lvar of
      { typ : Type.typ
      ; name : string
      ; offset : int
      }
  | Nd_gvar of
      { typ : Type.typ
      ; name : string
      }
  | Nd_addr of
      { typ : Type.typ
      ; operand : expr
      }
  | Nd_deref of
      { typ : Type.typ
      ; operand : expr
      }
  | Nd_funcall of
      { typ : Type.typ
      ; name : string
      ; args : expr list
      }
  | Nd_assign of
      { typ : Type.typ
      ; lhs : expr
      ; rhs : expr
      }

let type_of = function
  | Nd_num { typ; _ }
  | Nd_string { typ; _ }
  | Nd_cast { typ; _ }
  | Nd_add { typ; _ }
  | Nd_sub { typ; _ }
  | Nd_mul { typ; _ }
  | Nd_div { typ; _ }
  | Nd_eq { typ; _ }
  | Nd_ne { typ; _ }
  | Nd_lt { typ; _ }
  | Nd_le { typ; _ }
  | Nd_gt { typ; _ }
  | Nd_ge { typ; _ }
  | Nd_lvar { typ; _ }
  | Nd_gvar { typ; _ }
  | Nd_addr { typ; _ }
  | Nd_deref { typ; _ }
  | Nd_funcall { typ; _ }
  | Nd_assign { typ; _ } -> typ
;;

type stmt =
  | Stmt_expr of { expr : expr }
  | Stmt_return of { expr : expr }
  | Stmt_if of
      { condition : expr
      ; then_branch : stmt
      ; else_branch : stmt option
      }
  | Stmt_while of
      { condition : expr
      ; body : stmt
      }
  | Stmt_for of
      { init : expr option
      ; condition : expr option
      ; increment : expr option
      ; body : stmt
      }
  | Stmt_block of { statements : stmt list }

type function_def =
  { name : string
  ; params : (string * Type.typ) list
  ; return_type : Type.typ
  ; locals : (string * Type.typ) list
  ; body : stmt list
  ; num_vars : int
  ; stack_size : int
  }
