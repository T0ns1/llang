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
%token LBRACKET RBRACKET CONS BAR MATCH WITH TLIST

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
  | MATCH cond WITH opt_bar LBRACKET RBRACKET ARROW cond BAR ID CONS ID ARROW cond
                                                { Match ($2, $8, new_symbol $10, new_symbol $12, $14) }
  | MATCH cond WITH opt_bar ID CONS ID ARROW cond BAR LBRACKET RBRACKET ARROW cond
                                                { Match ($2, $14, new_symbol $5, new_symbol $7, $9) }

opt_bar:                        /* the first | of a match is optional */
  |                                             { () }
  | BAR                                         { () }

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
  | cons EQ  cons           { BinOp (Eq, $1, $3) }
  | cons NE  cons           { BinOp (Ne, $1, $3) }
  | cons LT  cons           { BinOp (Lt, $1, $3) }
  | cons LE  cons           { BinOp (Le, $1, $3) }
  | cons GT  cons           { BinOp (Gt, $1, $3) }
  | cons GE  cons           { BinOp (Ge, $1, $3) }
  | cons                    { $1 }

cons:                           /* E5: right-associative, below + and above == */
  | expr CONS cons          { Cons ($1, $3) }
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
  | LBRACKET RBRACKET       { Nil }
  | LBRACKET items RBRACKET { List.fold_right (fun e acc -> Cons (e, acc)) $2 Nil }
  | LPAREN cond COLON arrow RPAREN { Ascribe ($2, $4) }

items:                          /* [e1, ..., en] is e1 :: ... :: en :: [] */
  | cond                    { [$1] }
  | cond COMMA items        { $1 :: $3 }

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
  | TLIST base              { TList $2 }

field_types:
  | field_type              { [$1] }
  | field_type COMMA field_types { $1 :: $3 }

field_type:
  | ID COLON arrow         { ($1, $3) }


