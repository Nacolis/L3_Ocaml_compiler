open Ast.IR
open Mips

module Env = Map.Make(String)

let rec compile_expr e =
  match e with
  | Int n  -> [ Li (V0, n) ]
  | BinOp (op, lhs, rhs) ->
    compile_expr lhs
    @ [ Addi (SP, SP, -4)
      ; Sw (V0, 0, SP) ]
    @ compile_expr rhs
    @ [ Lw (T0, 0, SP)
      ; Addi (SP, SP, 4) ]
    @ [ (match op with
         | Add -> Add (V0, T0, V0)
         | Sub -> Sub (V0, T0, V0)
         | Mul -> Mul (V0, T0, V0)
         | Div -> Div (V0, T0, V0)) ]

let compile ir =
  { text = Baselib.builtins @ compile_expr ir
  ; data = [] }
