open Ast.IR
open Mips

module Env = Baselib.Env

type env = {
  vars: int Env.t;
  next_offset: int;
  strings: (string * string) list ref;
}

let rec compile_expr expr env =
  match expr with
  | Int n ->
    [ Li (V0, n) ]

  | Bool b ->
    [ Li (V0, if b then 1 else 0) ]

  | String s ->
    let label = Baselib.new_label () in
    env.strings := (label, s) :: !(env.strings) ;
    [ La (V0, label) ]

  | Var name ->
    let offset = Env.find name env.vars in
    [ Lw (V0, offset, FP) ]

  | Call (name, args) ->
    let push_args = List.flatten (List.map (fun arg ->
      compile_expr arg env @ [ Addi (SP, SP, -4); Sw (V0, 0, SP) ]
    ) (List.rev args)) in
    let call = match name with
      | "print_int" -> Jal "print_int"
      | "print_bool" -> Jal "print_bool"
      | "print_string" -> Jal "print_string"
      | "print_newline" -> Jal "print_newline"
      | "read_int" -> Jal "read_int"
      | "read_bool" -> Jal "read_bool"
      | "read_string" -> Jal "read_string"
      | _ -> Jal ("f_" ^ name)
    in
    let pop_args =
      if args = [] then []
      else [ Addi (SP, SP, 4 * List.length args) ]
    in
    push_args @ [ call ] @ pop_args

  | BinOp (op, lhs, rhs) ->
    let op_instr = match op with
      | Add -> Add (V0, T0, V0)
      | Sub -> Sub (V0, T0, V0)
      | Mul -> Mul (V0, T0, V0)
      | Div -> Div (V0, T0, V0)
      | Mod -> Rem (V0, T0, V0)
      | Lt  -> Slt (V0, T0, V0)
      | Le  -> Sle (V0, T0, V0)
      | Gt  -> Sgt (V0, T0, V0)
      | Ge  -> Sge (V0, T0, V0)
      | Eq  -> Seq (V0, T0, V0)
      | Neq -> Sne (V0, T0, V0)
      | And -> And (V0, T0, V0)
      | Or  -> Or  (V0, T0, V0)
    in
    compile_expr lhs env
    @ [ Addi (SP, SP, -4); Sw (V0, 0, SP) ]
    @ compile_expr rhs env
    @ [ Lw (T0, 0, SP); Addi (SP, SP, 4); op_instr ]

  | UnOp (Not, expr) ->
    compile_expr expr env
    @ [ Seq (V0, V0, Zero) ]

let rec compile_instr instr env =
  match instr with
  | Decl (name, value) ->
    let offset = env.next_offset in
    let env = { env with vars = Env.add name offset env.vars; next_offset = offset - 4 } in
    compile_expr value env
    @ [ Addi (SP, SP, -4); Sw (V0, 0, SP) ], env

  | Assign (name, value) ->
    let offset = Env.find name env.vars in
    compile_expr value env
    @ [ Sw (V0, offset, FP) ], env

  | If (cond, then_t, else_t) ->
    let label_else = Baselib.new_label () in
    let label_end = Baselib.new_label () in
    let then_code, then_env = compile_block then_t env in
    let else_code, else_env = compile_block else_t env in
    let then_cleanup = 
      let diff = env.next_offset - then_env.next_offset in
      if diff > 0 then [ Addi (SP, SP, diff) ] else []
    in
    let else_cleanup = 
      let diff = env.next_offset - else_env.next_offset in
      if diff > 0 then [ Addi (SP, SP, diff) ] else []
    in
    compile_expr cond env
    @ [ Beqz (V0, label_else) ]
    @ then_code
    @ then_cleanup
    @ [ B label_end; Label label_else ]
    @ else_code
    @ else_cleanup
    @ [ Label label_end ], env

  | While (cond, body) ->
    let label_start = Baselib.new_label () in
    let label_end = Baselib.new_label () in
    let body_code, body_env = compile_block body env in
    let body_cleanup = 
      let diff = env.next_offset - body_env.next_offset in
      if diff > 0 then [ Addi (SP, SP, diff) ] else []
    in
    [ Label label_start ]
    @ compile_expr cond env
    @ [ Beqz (V0, label_end) ]
    @ body_code
    @ body_cleanup
    @ [ B label_start; Label label_end ], env

  | Return value ->
    compile_expr value env
    @ [ Move (SP, FP); Lw (RA, 4, SP); Lw (FP, 0, SP); Addi (SP, SP, 8); Jr RA ], env

  | Expr value ->
    compile_expr value env, env

and compile_block block env =
  match block with
  | [] -> [], env
  | i :: rest ->
    let i_code, env = compile_instr i env in
    let rest_code, env = compile_block rest env in
    i_code @ rest_code, env

let compile_func_def f strings =
  let env = { vars = Env.empty; next_offset = -4; strings = strings } in
  let env = List.fold_left (fun (env, offset) name ->
    { vars = Env.add name offset env.vars; next_offset = env.next_offset; strings = env.strings }, offset + 4
  ) (env, 8) f.args |> fst in
  [ Label (if f.name = "main" then "main" else "f_" ^ f.name);
    Addi (SP, SP, -8);
    Sw (FP, 0, SP);
    Sw (RA, 4, SP);
    Move (FP, SP) ]
  @ fst (compile_block f.body env)
  @ (if f.name = "main" then [ Li (V0, 10); Syscall ] else [])
  @ [ Move (SP, FP);
      Lw (RA, 4, SP);
      Lw (FP, 0, SP);
      Addi (SP, SP, 8);
      Jr RA ]

let compile parsed =
  let strings = ref [] in
  let funcs_code = List.flatten (List.map (fun f -> compile_func_def f strings) parsed) in
  let data = List.map (fun (l, s) -> (l, Asciiz s)) !strings in
  let data = ("read_string_buffer", Space 256) :: data in
  { text = funcs_code @ Baselib._code_; data = data }
