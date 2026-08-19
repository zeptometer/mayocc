type expr =
  | Nd_num of { value : int }
  | Nd_string of
      { label : string
      ; length : int
      }
  | Nd_add of
      { left : expr
      ; right : expr
      }
  | Nd_sub of
      { left : expr
      ; right : expr
      }
  | Nd_mul of
      { left : expr
      ; right : expr
      }
  | Nd_div of
      { left : expr
      ; right : expr
      }
  | Nd_eq of
      { left : expr
      ; right : expr
      }
  | Nd_ne of
      { left : expr
      ; right : expr
      }
  | Nd_lt of
      { left : expr
      ; right : expr
      }
  | Nd_le of
      { left : expr
      ; right : expr
      }
  | Nd_gt of
      { left : expr
      ; right : expr
      }
  | Nd_ge of
      { left : expr
      ; right : expr
      }
  | Nd_lvar of
      { name : string
      ; offset : int
      }
  | Nd_gvar of { name : string }
  | Nd_addr of { operand : expr }
  | Nd_deref of { operand : expr }
  | Nd_sizeof of { operand : expr }
  | Nd_funcall of
      { name : string
      ; args : expr list
      }
  | Nd_assign of
      { lhs : expr
      ; rhs : expr
      }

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

type global = string * Type.typ

type string_literal =
  { label : string
  ; value : string
  }

type function_def =
  { name : string
  ; params : (string * Type.typ) list
  ; return_type : Type.typ
  ; locals : (string * Type.typ) list
  ; body : stmt list
  ; num_vars : int
  ; stack_size : int
  }
