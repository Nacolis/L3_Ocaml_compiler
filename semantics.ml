open Ast
open Ast.IR
open Baselib

exception Error of string * Lexing.position

type env = {
  vars: Ast.Syntax.typ Baselib.Env.t;
  funcs: (Ast.Syntax.typ * Ast.Syntax.typ list) Baselib.Env.t;
}

let rec analyze_expr expr env =
  match expr with
  | Syntax.Int n ->
    Int n.value, Syntax.TInt

  | Syntax.Bool b ->
    Bool b.value, Syntax.TBool

  | Syntax.String s ->
    String s.value, Syntax.TString

  | Syntax.Var { name; pos } ->
    begin match Env.find_opt name env.vars with
      | Some t -> Var name, t
      | None -> raise (Error ("Undefined variable: " ^ name, pos))
    end

  | Syntax.Call { name; args; pos } ->
    begin match Env.find_opt name env.funcs with
      | Some (ret_t, arg_types) ->
        if List.length args <> List.length arg_types then
          raise (Error ("Wrong number of arguments for " ^ name, pos)) ;
        let args_ir = List.map2 (fun arg expected_t ->
          let arg_ir, actual_t = analyze_expr arg env in
          if actual_t <> expected_t then
            raise (Error ("Type mismatch in call to " ^ name, pos)) ;
          arg_ir
        ) args arg_types in
        Call (name, args_ir), ret_t
      | None -> raise (Error ("Undefined function: " ^ name, pos))
    end

  | Syntax.BinOp { op; lhs; rhs; pos } ->
    let lhs, t_lhs = analyze_expr lhs env in
    let rhs, t_rhs = analyze_expr rhs env in
    begin match op with
      | Syntax.Add | Syntax.Sub | Syntax.Mul | Syntax.Div | Syntax.Mod ->
        if t_lhs = Syntax.TInt && t_rhs = Syntax.TInt then
          let op = match op with
            | Syntax.Add -> Add | Syntax.Sub -> Sub
            | Syntax.Mul -> Mul | Syntax.Div -> Div | Syntax.Mod -> Mod
            | _ -> assert false
          in
          BinOp (op, lhs, rhs), Syntax.TInt
        else
          raise (Error ("Arithmetic operators expect integers", pos))

      | Syntax.Lt | Syntax.Le | Syntax.Gt | Syntax.Ge ->
        if t_lhs = Syntax.TInt && t_rhs = Syntax.TInt then
          let op = match op with
            | Syntax.Lt -> Lt | Syntax.Le -> Le
            | Syntax.Gt -> Gt | Syntax.Ge -> Ge
            | _ -> assert false
          in
          BinOp (op, lhs, rhs), Syntax.TBool
        else
          raise (Error ("Comparison operators expect integers", pos))

      | Syntax.Eq | Syntax.Neq ->
        if t_lhs = t_rhs then
          let op = match op with
            | Syntax.Eq -> Eq | Syntax.Neq -> Neq
            | _ -> assert false
          in
          BinOp (op, lhs, rhs), Syntax.TBool
        else
          raise (Error ("Equality operators expect same types", pos))

      | Syntax.And | Syntax.Or ->
        if t_lhs = Syntax.TBool && t_rhs = Syntax.TBool then
          let op = match op with
            | Syntax.And -> And | Syntax.Or -> Or
            | _ -> assert false
          in
          BinOp (op, lhs, rhs), Syntax.TBool
        else
          raise (Error ("Logical operators expect booleans", pos))
    end

  | Syntax.UnOp { op; expr; pos } ->
    let expr, t = analyze_expr expr env in
    begin match op with
      | Syntax.Not ->
        if t = Syntax.TBool then
          UnOp (Not, expr), Syntax.TBool
        else
          raise (Error ("Logical not expects a boolean", pos))
    end

let rec analyze_instr instr env =
  match instr with
  | Syntax.Decl { name; value; pos } ->
    if Env.mem name env.vars then
      raise (Error ("Variable already declared: " ^ name, pos)) ;
    let value, t = analyze_expr value env in
    Decl (name, value), { env with vars = Env.add name t env.vars }

  | Syntax.Assign { name; value; pos } ->
    begin match Env.find_opt name env.vars with
      | Some t_var ->
        let value, t_val = analyze_expr value env in
        if t_var = t_val then
          Assign (name, value), env
        else
          raise (Error ("Type mismatch in assignment for " ^ name, pos))
      | None -> raise (Error ("Undefined variable: " ^ name, pos))
    end

  | Syntax.If { cond; then_t; else_t; pos } ->
    let cond, t_cond = analyze_expr cond env in
    if t_cond = Syntax.TBool then
      let then_t, _ = analyze_block then_t env in
      let else_t, _ = analyze_block else_t env in
      If (cond, then_t, else_t), env
    else
      raise (Error ("If condition must be a boolean", pos))

  | Syntax.While { cond; body; pos } ->
    let cond, t_cond = analyze_expr cond env in
    if t_cond = Syntax.TBool then
      let body, _ = analyze_block body env in
      While (cond, body), env
    else
      raise (Error ("While condition must be a boolean", pos))

  | Syntax.Return { value; _ } ->
    let value, _ = analyze_expr value env in
    Return value, env

  | Syntax.Expr { value; _ } ->
    let value, _ = analyze_expr value env in
    Expr value, env

and analyze_block block env =
  match block with
  | [] -> [], env
  | i :: rest ->
    let i, env = analyze_instr i env in
    let rest, env = analyze_block rest env in
    i :: rest, env

let analyze_func_def f env =
  let vars = List.fold_left (fun acc (name, t) -> Env.add name t acc) env.vars f.Syntax.args in
  let body, _ = analyze_block f.Syntax.body { env with vars = vars } in
  { name = f.Syntax.name
  ; args = List.map fst f.Syntax.args
  ; body = body }

let analyze parsed =
  let initial_env = { vars = Env.empty; funcs = Baselib._types_ } in
  let funcs, first_pos = List.fold_left (fun (acc, pos_opt) f ->
    if Env.mem f.Syntax.name acc then
      raise (Error ("Function already defined: " ^ f.Syntax.name, f.Syntax.pos)) ;
    let new_pos = match pos_opt with
      | None -> Some f.Syntax.pos
      | Some p -> Some p
    in
    Env.add f.Syntax.name (f.Syntax.ret_type, List.map snd f.Syntax.args) acc, new_pos
  ) (initial_env.funcs, None) parsed in
  let env = { initial_env with funcs = funcs } in
  if not (Env.mem "main" funcs) then begin
    let err_pos = match first_pos with
      | Some p -> p
      | None -> Lexing.dummy_pos
    in
    raise (Error ("No main function defined", err_pos))
  end ;
  List.map (fun f -> analyze_func_def f env) parsed
