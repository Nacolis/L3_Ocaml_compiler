module Syntax = struct
  type typ = TInt | TBool | TString | TVoid

  type binop = Add | Sub | Mul | Div | Mod
             | Eq | Neq | Lt | Le | Gt | Ge
             | And | Or

  type unop = Not

  type expr =
    | Int of { value: int
             ; pos: Lexing.position }
    | Bool of { value: bool
              ; pos: Lexing.position }
    | String of { value: string
                ; pos: Lexing.position }
    | Var of { name: string
             ; pos: Lexing.position }
    | Call of { name: string
              ; args: expr list
              ; pos: Lexing.position }
    | BinOp of { op: binop
               ; lhs: expr
               ; rhs: expr
               ; pos: Lexing.position }
    | UnOp of { op: unop
              ; expr: expr
              ; pos: Lexing.position }

  type instr =
    | Decl of { name: string
              ; value: expr
              ; pos: Lexing.position }
    | Assign of { name: string
                ; value: expr
                ; pos: Lexing.position }
    | If of { cond: expr
            ; then_t: block
            ; else_t: block
            ; pos: Lexing.position }
    | While of { cond: expr
               ; body: block
               ; pos: Lexing.position }
    | Return of { value: expr
                ; pos: Lexing.position }
    | Expr of { value: expr
              ; pos: Lexing.position }

  and block = instr list

  type func_def = { name: string
                  ; args: (string * typ) list
                  ; ret_type: typ
                  ; body: block
                  ; pos: Lexing.position }

  type prog = func_def list
end

module IR = struct
  type typ = TInt | TBool | TString | TVoid

  type binop = Add | Sub | Mul | Div | Mod
             | Eq | Neq | Lt | Le | Gt | Ge
             | And | Or

  type unop = Not

  type expr =
    | Int of int
    | Bool of bool
    | String of string
    | Var of string
    | Call of string * expr list
    | BinOp of binop * expr * expr
    | UnOp of unop * expr

  type instr =
    | Decl of string * expr
    | Assign of string * expr
    | If of expr * block * block
    | While of expr * block
    | Return of expr
    | Expr of expr

  and block = instr list

  type func_def = { name: string
                  ; args: string list
                  ; body: block }

  type prog = func_def list
end
