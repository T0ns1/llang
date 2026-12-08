%{
open Ast
open Symbols

(* To see parser errors, run with: ocamlyacc -v -b /tmp/parser_debug parser.mly so that files are generated to /tmp *)

%}

%token <int> INT
%token PLUS MINUS TIMES DIV MOD LPAREN RPAREN EOF
%token TRUE FALSE AND OR NOT 
%token EQ NE LT LE GT GE
%token IF THEN ELSE
%token <string> ID
%token LET ASSIGN IN
%token REC ANDDEF
%token FUN ARROW
%token TINT TBOOL COLON
%token LBRACE RBRACE DOT COMMA

%start main
%type <Ast.ast> main

%%
main:
  cond EOF                  { $1 }

cond:
  | disj                                        { $1 }
  | LET REC rec_defs IN cond                    { LetRec ($3, $5) } 
  | LET ID ASSIGN cond IN cond                  { Let ((new_symbol $2), $4, $6) }
  | IF cond THEN cond ELSE cond                 { If ($2, $4, $6) }
  | FUN LPAREN ID COLON arrow RPAREN ARROW cond { Fun ((new_symbol $3), $5, $8) } 

rec_defs:                       
  | rec_def                                     { [$1] }
  | rec_def ANDDEF rec_defs                     { $1 :: $3 }

rec_def:
  | ID ASSIGN FUN LPAREN ID COLON arrow RPAREN COLON base ARROW cond 
    { ((new_symbol $1), (new_symbol $5), $7, $10, $12) }

disj:
  | disj OR conj            { BinOp (Or, $1, $3) }
  | conj                    { $1 }

conj:
  | conj AND comp           { BinOp (And, $1, $3) }
  | comp                    { $1 }

comp:
  | expr EQ  expr           { BinOp (Eq, $1, $3) }
  | expr NE  expr           { BinOp (Ne, $1, $3) }
  | expr LT  expr           { BinOp (Lt, $1, $3) }
  | expr LE  expr           { BinOp (Le, $1, $3) }
  | expr GT  expr           { BinOp (Gt, $1, $3) }
  | expr GE  expr           { BinOp (Ge, $1, $3) }
  | expr                    { $1 }

expr:
  | expr PLUS  term         { BinOp (Add, $1, $3) }
  | expr MINUS term         { BinOp (Sub, $1, $3) }
  | term                    { $1 }

term:
  | term TIMES unary        { BinOp (Mul, $1, $3) }
  | term DIV   unary        { BinOp (Div, $1, $3) }
  | term MOD   unary        { BinOp (Mod, $1, $3) }
  | unary                   { $1 }

unary:
  | MINUS unary             { UnOp (Neg, $2) }
  | call                    { $1 }

call:
  | call factor             { App ($1, $2) }
  | NOT factor              { UnOp (Not, $2) }
  | factor                  { $1 }

factor:
  | INT                     { Num $1 }
  | ID                      { Id (new_symbol $1) }
  | TRUE                    { Bool true }
  | FALSE                   { Bool false }
  | LPAREN cond RPAREN      { $2 }
  | LBRACE fields RBRACE    { Record $2 }
  | factor DOT ID           { Field ($1, $3) }

fields:
  | field                   { [$1] } 
  | field COMMA fields      { $1 :: $3 }

field:
  | ID ASSIGN cond          { ($1, $3) }

arrow:
  | base ARROW arrow        { TArrow ($1, $3) }
  | base                    { $1 }

base:
  | TINT                    { TInt }
  | TBOOL                   { TBool }
  | LPAREN arrow RPAREN     { $2 }
  | LBRACE field_types RBRACE { t_record $2 }

field_types:
  | field_type              { [$1] }
  | field_type COMMA field_types { $1 :: $3 }

field_type:
  | ID COLON arrow         { ($1, $3) }


