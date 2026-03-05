open Ast.Syntax
open Mips

module Env = Map.Make(String)

let _types_ = 
  Env.empty
  |> Env.add "print_int" (TVoid, [TInt])
  |> Env.add "print_bool" (TVoid, [TBool])
  |> Env.add "print_string" (TVoid, [TString])
  |> Env.add "print_newline" (TVoid, [])
  |> Env.add "read_int" (TInt, [])
  |> Env.add "read_bool" (TBool, [])
  |> Env.add "read_string" (TString, [])

let label_counter = ref 0
let new_label () =
  let l = Printf.sprintf "L%d" !label_counter in
  incr label_counter ;
  l

let _code_ = [
  Label "print_int";
  Lw (A0, 0, SP);
  Li (V0, 1);
  Syscall;
  Jr RA;

  Label "print_bool";
  Lw (T0, 0, SP);
  Beqz (T0, "print_bool_false");
  Li (V0, 1);
  Li (A0, 1);
  Syscall;
  Jr RA;
  Label "print_bool_false";
  Li (V0, 1);
  Li (A0, 0);
  Syscall;
  Jr RA;

  Label "print_string";
  Lw (A0, 0, SP);
  Li (V0, 4);
  Syscall;
  Jr RA;

  Label "print_newline";
  Li (A0, 10);
  Li (V0, 11);
  Syscall;
  Jr RA;

  Label "read_int";
  Li (V0, 5);
  Syscall;
  Jr RA;

  Label "read_bool";
  Li (V0, 5);
  Syscall;
  Sne (V0, V0, Zero);
  Jr RA;

  Label "read_string";
  La (A0, "read_string_buffer");
  Li (A1, 256);
  Li (V0, 8);
  Syscall;
  Move (V0, A0);
  Jr RA;
]
