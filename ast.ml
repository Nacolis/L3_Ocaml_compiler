module Syntax = struct
  type binop = Add | Sub | Mul | Div

  type expr =
    | Int of { value: int
             ; pos: Lexing.position }
    | BinOp of { op: binop
               ; lhs: expr
               ; rhs: expr
               ; pos: Lexing.position }
end

module IR = struct
  type binop = Add | Sub | Mul | Div

  type expr =
    | Int of int
    | BinOp of binop * expr * expr
end
