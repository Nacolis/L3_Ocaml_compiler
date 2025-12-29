type reg =
  | Zero | V0 | A0 | T0 | T1 | SP | RA

type label = string

type instr =
  | Li    of reg * int
  | Add   of reg * reg * reg
  | Sub   of reg * reg * reg
  | Mul   of reg * reg * reg
  | Div   of reg * reg * reg
  | Sw    of reg * int * reg (* Instruction pour stocker une valeur depuis un registre vers la mémoire *)
  | Lw    of reg * int * reg (*⬆️Inverse *)
  | Addi  of reg * reg * int 
  | Move  of reg * reg
  | Syscall

type directive =
  | Asciiz of string

type decl = label * directive

type asm = { text: instr list ; data: decl list }

let ps = Printf.sprintf (* alias raccourci *)

let fmt_reg = function
  | Zero -> "$zero"
  | V0   -> "$v0"
  | A0   -> "$a0"
  | T0   -> "$t0"
  | T1   -> "$t1"
  | SP   -> "$sp"
  | RA   -> "$ra"

let fmt_instr = function
  | Li (r, i) -> ps "  li %s, %d" (fmt_reg r) i
  | Add (rd, rs, rt) -> ps "  add %s, %s, %s" (fmt_reg rd) (fmt_reg rs) (fmt_reg rt)
  | Sub (rd, rs, rt) -> ps "  sub %s, %s, %s" (fmt_reg rd) (fmt_reg rs) (fmt_reg rt)
  | Mul (rd, rs, rt) -> ps "  mul %s, %s, %s" (fmt_reg rd) (fmt_reg rs) (fmt_reg rt)
  | Div (rd, rs, rt) -> ps "  div %s, %s, %s" (fmt_reg rd) (fmt_reg rs) (fmt_reg rt)
  | Sw (r, i, ra) -> ps "  sw %s, %d(%s)" (fmt_reg r) i (fmt_reg ra)
  | Lw (r, i, ra) -> ps "  lw %s, %d(%s)" (fmt_reg r) i (fmt_reg ra)
  | Addi (rd, rs, i) -> ps "  addi %s, %s, %d" (fmt_reg rd) (fmt_reg rs) i
  | Move (rd, rs) -> ps "  move %s, %s" (fmt_reg rd) (fmt_reg rs)
  | Syscall -> "  syscall"

let fmt_dir = function
  | Asciiz (s) -> ps ".asciiz \"%s\"" s

let emit oc asm =
  Printf.fprintf oc ".text\n.globl main\nmain:\n" ;
  List.iter (fun i -> Printf.fprintf oc "%s\n" (fmt_instr i)) asm.text ;
  Printf.fprintf oc "  move $a0, $v0\n  li $v0, 1\n  syscall\n  jr $ra\n" ;
  Printf.fprintf oc "\n.data\n" ;
  List.iter (fun (l, d) -> Printf.fprintf oc "%s: %s\n" l (fmt_dir d)) asm.data
