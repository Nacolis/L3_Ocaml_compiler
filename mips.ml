type reg =
  | Zero | V0 | A0 | A1 | T0 | T1 | SP | RA | FP

type label = string

type instr =
  | Li    of reg * int
  | Add   of reg * reg * reg
  | Sub   of reg * reg * reg
  | Mul   of reg * reg * reg
  | Div   of reg * reg * reg
  | Rem   of reg * reg * reg
  | And   of reg * reg * reg
  | Or    of reg * reg * reg
  | Not   of reg * reg
  | Seq   of reg * reg * reg
  | Sne   of reg * reg * reg
  | Slt   of reg * reg * reg
  | Sle   of reg * reg * reg
  | Sgt   of reg * reg * reg
  | Sge   of reg * reg * reg
  | Sw    of reg * int * reg
  | Lw    of reg * int * reg
  | La    of reg * label
  | Addi  of reg * reg * int
  | Move  of reg * reg
  | B     of label
  | Beqz  of reg * label
  | Bnez  of reg * label
  | J     of label
  | Jal   of label
  | Jr    of reg
  | Label of label
  | Syscall

type directive =
  | Asciiz of string
  | Space of int

type decl = label * directive

type asm = { text: instr list ; data: decl list }

let ps = Printf.sprintf (* alias raccourci *)

let fmt_reg = function
  | Zero -> "$zero"
  | V0   -> "$v0"
  | A0   -> "$a0"
  | A1   -> "$a1"
  | T0   -> "$t0"
  | T1   -> "$t1"
  | SP   -> "$sp"
  | RA   -> "$ra"
  | FP   -> "$fp"

let fmt_instr = function
  | Li (r, i) -> ps "  li %s, %d" (fmt_reg r) i
  | Add (rd, rs, rt) -> ps "  add %s, %s, %s" (fmt_reg rd) (fmt_reg rs) (fmt_reg rt)
  | Sub (rd, rs, rt) -> ps "  sub %s, %s, %s" (fmt_reg rd) (fmt_reg rs) (fmt_reg rt)
  | Mul (rd, rs, rt) -> ps "  mul %s, %s, %s" (fmt_reg rd) (fmt_reg rs) (fmt_reg rt)
  | Div (rd, rs, rt) -> ps "  div %s, %s, %s" (fmt_reg rd) (fmt_reg rs) (fmt_reg rt)
  | Rem (rd, rs, rt) -> ps "  rem %s, %s, %s" (fmt_reg rd) (fmt_reg rs) (fmt_reg rt)
  | And (rd, rs, rt) -> ps "  and %s, %s, %s" (fmt_reg rd) (fmt_reg rs) (fmt_reg rt)
  | Or (rd, rs, rt) -> ps "  or %s, %s, %s" (fmt_reg rd) (fmt_reg rs) (fmt_reg rt)
  | Not (rd, rs) -> ps "  not %s, %s" (fmt_reg rd) (fmt_reg rs)
  | Seq (rd, rs, rt) -> ps "  seq %s, %s, %s" (fmt_reg rd) (fmt_reg rs) (fmt_reg rt)
  | Sne (rd, rs, rt) -> ps "  sne %s, %s, %s" (fmt_reg rd) (fmt_reg rs) (fmt_reg rt)
  | Slt (rd, rs, rt) -> ps "  slt %s, %s, %s" (fmt_reg rd) (fmt_reg rs) (fmt_reg rt)
  | Sle (rd, rs, rt) -> ps "  sle %s, %s, %s" (fmt_reg rd) (fmt_reg rs) (fmt_reg rt)
  | Sgt (rd, rs, rt) -> ps "  sgt %s, %s, %s" (fmt_reg rd) (fmt_reg rs) (fmt_reg rt)
  | Sge (rd, rs, rt) -> ps "  sge %s, %s, %s" (fmt_reg rd) (fmt_reg rs) (fmt_reg rt)
  | Sw (r, i, ra) -> ps "  sw %s, %d(%s)" (fmt_reg r) i (fmt_reg ra)
  | Lw (r, i, ra) -> ps "  lw %s, %d(%s)" (fmt_reg r) i (fmt_reg ra)
  | La (r, l) -> ps "  la %s, %s" (fmt_reg r) l
  | Addi (rd, rs, i) -> ps "  addi %s, %s, %d" (fmt_reg rd) (fmt_reg rs) i
  | Move (rd, rs) -> ps "  move %s, %s" (fmt_reg rd) (fmt_reg rs)
  | B (l) -> ps "  b %s" l
  | Beqz (r, l) -> ps "  beqz %s, %s" (fmt_reg r) l
  | Bnez (r, l) -> ps "  bnez %s, %s" (fmt_reg r) l
  | J (l) -> ps "  j %s" l
  | Jal (l) -> ps "  jal %s" l
  | Jr (r) -> ps "  jr %s" (fmt_reg r)
  | Label (l) -> ps "%s:" l
  | Syscall -> "  syscall"

let fmt_dir = function
  | Asciiz (s) -> ps ".asciiz \"%s\"" s
  | Space (n) -> ps ".space %d" n

let emit oc asm =
  Printf.fprintf oc ".text\n.globl main\n" ;
  List.iter (fun i -> Printf.fprintf oc "%s\n" (fmt_instr i)) asm.text ;
  Printf.fprintf oc "\n.data\n" ;
  List.iter (fun (l, d) -> Printf.fprintf oc "%s: %s\n" l (fmt_dir d)) asm.data
