(* This module contains the typed abstract syntax tree for the language *)

open Symbols
open Ast

type ast_typed = 
  | Num of int
  | Bool of bool
  | Id of symbol * l_type
  | Let of symbol * ast_typed * ast_typed * l_type
  | If of ast_typed * ast_typed * ast_typed * l_type
  | BinOp of Ast.bin_op * ast_typed * ast_typed * l_type
  | UnOp of Ast.un_op * ast_typed * l_type
  | Fun of symbol * l_type * ast_typed * l_type
  | App of ast_typed * ast_typed * l_type
  | LetRec of (symbol * symbol * l_type * l_type * ast_typed) list * ast_typed * l_type
  | Record of (string * ast_typed) list * l_type   (* fields in source order; the type is sorted *)
  | Field of ast_typed * string * l_type
  | Nil of l_type                                  (* E5: [] with its list type *)
  | Cons of ast_typed * ast_typed * l_type
  | Match of ast_typed * ast_typed * symbol * symbol * ast_typed * l_type

let type_of = function
  | Num _ -> TInt
  | Bool _ -> TBool
  | Id (_, t) -> t
  | Let (_, _, _, t) -> t
  | If (_, _, _, t) -> t
  | BinOp (_, _, _, t) -> t
  | UnOp (_, _, t) -> t
  | Fun (_, _, _, t) -> t
  | App (_, _, t) -> t
  | LetRec (_, _, t) -> t
  | Record (_, t) -> t
  | Field (_, _, t) -> t
  | Nil t -> t
  | Cons (_, _, t) -> t
  | Match (_, _, _, _, _, t) -> t





