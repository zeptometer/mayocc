open! Base

type expr =
  | Nd_num of
      { typ : Ast.typ
      ; value : int
      }
  | Nd_add of
      { typ : Ast.typ
      ; left : expr
      ; right : expr
      }
  | Nd_sub of
      { typ : Ast.typ
      ; left : expr
      ; right : expr
      }
  | Nd_mul of
      { typ : Ast.typ
      ; left : expr
      ; right : expr
      }
  | Nd_div of
      { typ : Ast.typ
      ; left : expr
      ; right : expr
      }
  | Nd_eq of
      { typ : Ast.typ
      ; left : expr
      ; right : expr
      }
  | Nd_ne of
      { typ : Ast.typ
      ; left : expr
      ; right : expr
      }
  | Nd_lt of
      { typ : Ast.typ
      ; left : expr
      ; right : expr
      }
  | Nd_le of
      { typ : Ast.typ
      ; left : expr
      ; right : expr
      }
  | Nd_gt of
      { typ : Ast.typ
      ; left : expr
      ; right : expr
      }
  | Nd_ge of
      { typ : Ast.typ
      ; left : expr
      ; right : expr
      }
  | Nd_lvar of
      { typ : Ast.typ
      ; name : string
      ; offset : int
      }
  | Nd_addr of
      { typ : Ast.typ
      ; operand : expr
      }
  | Nd_deref of
      { typ : Ast.typ
      ; operand : expr
      }
  | Nd_funcall of
      { typ : Ast.typ
      ; name : string
      ; args : expr list
      }
  | Nd_assign of
      { typ : Ast.typ
      ; lhs : expr
      ; rhs : expr
      }

let type_of = function
  | Nd_num { typ; _ }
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
  ; params : (string * Ast.typ) list
  ; return_type : Ast.typ
  ; locals : (string * Ast.typ) list
  ; body : stmt list
  ; num_vars : int
  ; stack_size : int
  }
