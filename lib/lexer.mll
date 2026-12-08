{
  open Parser
  exception Lexing_error of string
}

rule read = parse
  | [' ' '\t' '\r' ]         { read lexbuf }       (* skip whitespace *)
  | "\n"                     { Lexing.new_line lexbuf; read lexbuf }       (* newline*)
  | ['0'-'9']+ as i          { match int_of_string_opt i with   (* 32-bit: at most 2147483647 *)
                               | Some n when n <= 2147483647 -> INT n
                               | _ -> raise (Lexing_error ("integer literal out of range: " ^ i)) }
  | '+'                      { PLUS }
  | '-'                      { MINUS }
  | '*'                      { TIMES }
  | '/'                      { DIV }
  | '%'                      { MOD }
  | '('                      { LPAREN }
  | ')'                      { RPAREN }
  | '{'                      { LBRACE }
  | '}'                      { RBRACE }
  | ','                      { COMMA }
  | '.'                      { DOT }
  | '['                      { LBRACKET }
  | ']'                      { RBRACKET }
  | "::"                     { CONS }
  | '|'                      { BAR }

  | "true"                   { TRUE }
  | "false"                  { FALSE }
  | "&&"                     { AND }
  | "||"                     { OR }
  | "not"                    { NOT }

  | "if"                     { IF }
  | "then"                   { THEN }
  | "else"                   { ELSE }

  | "=="                      { EQ }
  | "<"                      { LT }
  | ">"                      { GT }
  | "<="                     { LE }
  | ">="                     { GE }
  | "!="                     { NE }

  | "let"                    { LET }
  | "rec"                    { REC }
  | "and"                     { ANDDEF }
  | "="                      { ASSIGN }
  | "in"                     { IN }

  | "fun"                    { FUN }
  | "->"                     { ARROW }

  | "int"                    { TINT }
  | "bool"                   { TBOOL }
  | ":"                      { COLON }
  | "list"                   { TLIST }

  | "match"                  { MATCH }
  | "with"                   { WITH }

  | ['a'-'z' 'A'-'Z' '_'] ['a'-'z' 'A'-'Z' '0'-'9' '_']* as id { ID id }

  | eof                      { EOF }
  | _ as c                   { raise (Lexing_error (Printf.sprintf "Unexpected char: %c" c)) }