%{
  open Ast
  open Ast.Syntax
%}

%token <int> Lint
%token Ladd Lsub Lmul Ldiv
%token Lpar Rpar
%token Lend

%left Ladd Lsub
%left Lmul Ldiv

%start prog

%type <Ast.Syntax.expr> prog

%%

prog:
| e = expr; Lend { e }
;

expr:
| n = Lint {
  Int { value = n ; pos = $startpos(n) }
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
| Lpar; e = expr; Rpar { e }
;
