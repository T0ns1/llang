(* This module contains the abstract syntax tree for the language *)

open Symbols

type l_type = 
  | TInt
  | TBool
  | TArrow of l_type * l_type
  | TRecord of (string * l_type) list

let t_record fields =
  TRecord (List.sort (fun (a, _) (b, _) -> compare a b) fields)

type bin_op =   
  | Add
  | Sub
  | Mul
  | Div
  | Mod
  | And
  | Or
  | Eq
  | Ne
  | Lt
  | Le
  | Gt
  | Ge

type un_op = 
  | Neg
  | Not

type ast = 
  | Num of int
  | Bool of bool
  | Id of symbol
  | BinOp of bin_op * ast * ast
  | UnOp of un_op * ast
  | Let of symbol * ast * ast
  | If of ast * ast * ast
  | Fun of symbol * l_type * ast
  | App of ast * ast
  | LetRec of (symbol * symbol * l_type * l_type * ast) list * ast
  | Record of (string * ast) list
  | Field of ast * string



