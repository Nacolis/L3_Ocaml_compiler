%{
  open Ast.Syntax
%}

%token <int> Lint
%token <bool> Lbool
%token <string> Lident Lstring
%token Lvar Lreturn Lif Lelse Lwhile Lfunc
%token Tint Tbool Tstring Tvoid
%token Ladd Lsub Lmul Ldiv Lmod
%token Leq Lneq Llt Lle Lgt Lge
%token Lassign Laddassign Lsubassign Lmulassign Ldivassign Lmodassign
%token Land Lor Lnot
%token Lpar Rpar Lbra Rbra
%token Lcomma Lsc
%token Lend

%left Lor
%left Land
%left Leq Lneq
%left Llt Lle Lgt Lge
%left Ladd Lsub
%left Lmul Ldiv Lmod
%nonassoc Lnot

%start prog

%type <Ast.Syntax.prog> prog

%%

prog:
| l = list(func_def); Lend { l }
;

func_def:
| Lfunc; ret = typ; id = Lident; Lpar; args = separated_list(Lcomma, arg); Rpar; b = block {
  { name = id; args = args; ret_type = ret; body = b; pos = $startpos(id) }
}
;

arg:
| t = typ; id = Lident { (id, t) }
;

typ:
| Tint { TInt }
| Tbool { TBool }
| Tstring { TString }
| Tvoid { TVoid }
;

block:
| Lbra; l = list(instr); Rbra { l }
;

instr:
| Lvar; id = Lident; Lassign; e = expr; Lsc {
  Decl { name = id; value = e; pos = $startpos(id) }
}
| id = Lident; Lassign; e = expr; Lsc {
  Assign { name = id; value = e; pos = $startpos(id) }
}
| id = Lident; Laddassign; e = expr; Lsc {
  Assign { name = id; value = BinOp { op = Add; lhs = Var { name = id; pos = $startpos(id) }; rhs = e; pos = $startpos(id) }; pos = $startpos(id) }
}
| id = Lident; Lsubassign; e = expr; Lsc {
  Assign { name = id; value = BinOp { op = Sub; lhs = Var { name = id; pos = $startpos(id) }; rhs = e; pos = $startpos(id) }; pos = $startpos(id) }
}
| id = Lident; Lmulassign; e = expr; Lsc {
  Assign { name = id; value = BinOp { op = Mul; lhs = Var { name = id; pos = $startpos(id) }; rhs = e; pos = $startpos(id) }; pos = $startpos(id) }
}
| id = Lident; Ldivassign; e = expr; Lsc {
  Assign { name = id; value = BinOp { op = Div; lhs = Var { name = id; pos = $startpos(id) }; rhs = e; pos = $startpos(id) }; pos = $startpos(id) }
}
| id = Lident; Lmodassign; e = expr; Lsc {
  Assign { name = id; value = BinOp { op = Mod; lhs = Var { name = id; pos = $startpos(id) }; rhs = e; pos = $startpos(id) }; pos = $startpos(id) }
}
| Lif; Lpar; c = expr; Rpar; t = block; Lelse; e = block {
  If { cond = c; then_t = t; else_t = e; pos = $startpos($1) }
}
| Lif; Lpar; c = expr; Rpar; t = block {
  If { cond = c; then_t = t; else_t = []; pos = $startpos($1) }
}
| Lwhile; Lpar; c = expr; Rpar; b = block {
  While { cond = c; body = b; pos = $startpos($1) }
}
| Lreturn; e = expr; Lsc {
  Return { value = e; pos = $startpos($1) }
}
| e = expr; Lsc {
  Expr { value = e; pos = $startpos(e) }
}
;

expr:
| n = Lint {
  Int { value = n ; pos = $startpos(n) }
}
| b = Lbool {
  Bool { value = b ; pos = $startpos(b) }
}
| s = Lstring {
  String { value = s ; pos = $startpos(s) }
}
| id = Lident {
  Var { name = id ; pos = $startpos(id) }
}
| id = Lident; Lpar; args = separated_list(Lcomma, expr); Rpar {
  Call { name = id; args = args; pos = $startpos(id) }
}
| e1 = expr; Ladd; e2 = expr {
  BinOp { op = Add; lhs = e1; rhs = e2; pos = $startpos($2) }
}
| e1 = expr; Lsub; e2 = expr {
  BinOp { op = Sub; lhs = e1; rhs = e2; pos = $startpos($2) }
}
| e1 = expr; Lmul; e2 = expr {
  BinOp { op = Mul; lhs = e1; rhs = e2; pos = $startpos($2) }
}
| e1 = expr; Ldiv; e2 = expr {
  BinOp { op = Div; lhs = e1; rhs = e2; pos = $startpos($2) }
}
| e1 = expr; Lmod; e2 = expr {
  BinOp { op = Mod; lhs = e1; rhs = e2; pos = $startpos($2) }
}
| e1 = expr; Leq; e2 = expr {
  BinOp { op = Eq; lhs = e1; rhs = e2; pos = $startpos($2) }
}
| e1 = expr; Lneq; e2 = expr {
  BinOp { op = Neq; lhs = e1; rhs = e2; pos = $startpos($2) }
}
| e1 = expr; Llt; e2 = expr {
  BinOp { op = Lt; lhs = e1; rhs = e2; pos = $startpos($2) }
}
| e1 = expr; Lle; e2 = expr {
  BinOp { op = Le; lhs = e1; rhs = e2; pos = $startpos($2) }
}
| e1 = expr; Lgt; e2 = expr {
  BinOp { op = Gt; lhs = e1; rhs = e2; pos = $startpos($2) }
}
| e1 = expr; Lge; e2 = expr {
  BinOp { op = Ge; lhs = e1; rhs = e2; pos = $startpos($2) }
}
| e1 = expr; Land; e2 = expr {
  BinOp { op = And; lhs = e1; rhs = e2; pos = $startpos($2) }
}
| e1 = expr; Lor; e2 = expr {
  BinOp { op = Or; lhs = e1; rhs = e2; pos = $startpos($2) }
}
| Lnot; e = expr {
  UnOp { op = Not; expr = e; pos = $startpos($1) }
}
| Lpar; e = expr; Rpar { e }
;
