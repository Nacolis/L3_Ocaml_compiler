open Ast
open Ast.IR
open Baselib

exception Error of string * Lexing.position

let rec analyze_expr expr env =
  match expr with
  | Syntax.Int n -> Int n.value
  | Syntax.BinOp { op; lhs; rhs; _ } ->
    let lhs = analyze_expr lhs env in
    let rhs = analyze_expr rhs env in
    let op = match op with
      | Syntax.Add -> Add
      | Syntax.Sub -> Sub
      | Syntax.Mul -> Mul
      | Syntax.Div -> Div
    in
    BinOp (op, lhs, rhs)

let analyze parsed =
  analyze_expr parsed Baselib._types_
