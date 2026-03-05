{
  open Parser
  exception Error of char
}

let num = ['0'-'9']
let alpha = ['a'-'z' 'A'-'Z' '_']
let ident = alpha (alpha | num)*

rule token = parse
| eof             { Lend }
| [ ' ' '\t' ]    { token lexbuf }
| '\n'            { Lexing.new_line lexbuf; token lexbuf }
| num+ as n       { Lint (int_of_string n) }
| '"' ([^ '"']* as s) '"' { Lstring s }
| "true"          { Lbool true }
| "false"         { Lbool false }
| "var"           { Lvar }
| "function"      { Lfunc }
| "return"        { Lreturn }
| "if"            { Lif }
| "else"          { Lelse }
| "while"         { Lwhile }
| "int"           { Tint }
| "bool"          { Tbool }
| "string"        { Tstring }
| "void"          { Tvoid }
| ident as id     { Lident id }
| "+="            { Laddassign }
| "-="            { Lsubassign }
| "*="            { Lmulassign }
| "/="            { Ldivassign }
| "%="            { Lmodassign }
| "+"             { Ladd }
| "-"             { Lsub }
| "*"             { Lmul }
| "/"             { Ldiv }
| "%"             { Lmod }
| "=="            { Leq }
| "!="            { Lneq }
| "<="            { Lle }
| "<"             { Llt }
| ">="            { Lge }
| ">"             { Lgt }
| "="             { Lassign }
| "&&"            { Land }
| "||"            { Lor }
| "!"             { Lnot }
| "("             { Lpar }
| ")"             { Rpar }
| "{"             { Lbra }
| "}"             { Rbra }
| ","             { Lcomma }
| ";"             { Lsc }
| _ as c          { raise (Error c) }
