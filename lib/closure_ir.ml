(* The program after closure conversion *)

open Symbols

type cexp =
  | Num of int
  | Bool of bool
  | Var of symbol * Ast.l_type
  | BinOp of Ast.bin_op * cexp * cexp * Ast.l_type
  | UnOp of Ast.un_op * cexp * Ast.l_type
  | If of cexp * cexp * cexp * Ast.l_type
  | Let of symbol * cexp * cexp * Ast.l_type
  | MakeClosure of int * (symbol * Ast.l_type) list * Ast.l_type
      (* hoisted function id, variables to capture, the closure's type *)
  | Apply of cexp * cexp * Ast.l_type   (* call a closure with an argument *)
  | LetRec of (symbol * int * Ast.l_type) list * (symbol * Ast.l_type) list * cexp * Ast.l_type
      (* E7: each function (name, hoisted id, type); the shared variables,
         which come first in the ONE environment the whole group shares,
         followed by the functions' own closures; the body; its type *)
  | Record of (string * cexp) list * Ast.l_type   (* E4: fields in source order; sorted type *)
  | Field of cexp * string * Ast.l_type           (* E4: e.l; t is the field's type *)
  | Nil of Ast.l_type                             (* E5: [], with its list type *)
  | Cons of cexp * cexp * Ast.l_type              (* E5: head :: tail *)
  | Match of cexp * cexp * symbol * symbol * cexp * Ast.l_type
      (* E5: match e with [] -> e1 | x :: xs -> e2 *)

let type_of = function
  | Num _ -> Ast.TInt
  | Bool _ -> Ast.TBool
  | Var (_, t) -> t
  | BinOp (_, _, _, t) -> t
  | UnOp (_, _, t) -> t
  | If (_, _, _, t) -> t
  | Let (_, _, _, t) -> t
  | MakeClosure (_, _, t) -> t
  | Apply (_, _, t) -> t
  | LetRec (_, _, _, t) -> t
  | Record (_, t) -> t
  | Field (_, _, t) -> t
  | Nil t -> t
  | Cons (_, _, t) -> t
  | Match (_, _, _, _, _, t) -> t

type fundef = {
  id : int;                             (* f_0, f_1, ... *)
  param : symbol * Ast.l_type;
  env : (symbol * Ast.l_type) list;     (* the free variables, in layout order *)
  body : cexp;
  ret : Ast.l_type;                     (* = the type of body *)
}

type program = { funs : fundef list; main : cexp }

(* ---------- Printing (llang --cc) ---------- *)

let string_of_type = Parser_utils.string_of_btype

let string_of_var (x, t) = string_of_symbol x ^ " : " ^ string_of_type t

(* Fully parenthesised, so the structure is unambiguous. *)
let rec string_of_cexp = function
  | Num n -> string_of_int n
  | Bool b -> string_of_bool b
  | Var (x, _) -> string_of_symbol x
  | BinOp (op, a, b, _) ->
      "(" ^ string_of_cexp a ^ " " ^ Parser_utils.unparse_bin_op op ^ " " ^ string_of_cexp b ^ ")"
  | UnOp (op, a, _) -> "(" ^ Parser_utils.unparse_un_op op ^ string_of_cexp a ^ ")"
  | If (c, a, b, _) ->
      "(if " ^ string_of_cexp c ^ " then " ^ string_of_cexp a ^ " else " ^ string_of_cexp b ^ ")"
  | Let (x, a, b, _) ->
      "(let " ^ string_of_symbol x ^ " = " ^ string_of_cexp a ^ " in " ^ string_of_cexp b ^ ")"
  | MakeClosure (id, env, _) ->
      "closure(f_" ^ string_of_int id ^ ", ["
      ^ String.concat ", " (List.map (fun (x, _) -> string_of_symbol x) env) ^ "])"
  | Apply (f, a, _) -> "(" ^ string_of_cexp f ^ " " ^ string_of_cexp a ^ ")"
  | LetRec (funs, shared, e, _) ->
      "(let rec "
      ^ String.concat " and "
          (List.map (fun (f, id, _) -> string_of_symbol f ^ " = closure(f_" ^ string_of_int id ^ ")") funs)
      ^ " sharing [" ^ String.concat ", " (List.map (fun (x, _) -> string_of_symbol x) shared) ^ "]"
      ^ " in " ^ string_of_cexp e ^ ")"
  | Record (fields, _) ->
      "{" ^ String.concat ", " (List.map (fun (l, e) -> l ^ " = " ^ string_of_cexp e) fields) ^ "}"
  | Field (e, l, _) -> string_of_cexp e ^ "." ^ l
  | Nil _ -> "[]"
  | Cons (a, b, _) -> "(" ^ string_of_cexp a ^ " :: " ^ string_of_cexp b ^ ")"
  | Match (e, a, x, xs, b, _) ->
      "(match " ^ string_of_cexp e ^ " with [] -> " ^ string_of_cexp a
      ^ " | " ^ string_of_symbol x ^ " :: " ^ string_of_symbol xs ^ " -> " ^ string_of_cexp b ^ ")"

let string_of_fundef f =
  "f_" ^ string_of_int f.id
  ^ "(env {" ^ String.concat ", " (List.map string_of_var f.env) ^ "}, "
  ^ string_of_var f.param ^ ") : " ^ string_of_type f.ret ^ " =\n  "
  ^ string_of_cexp f.body ^ "\n"

let string_of_program p =
  String.concat "" (List.map string_of_fundef p.funs)
  ^ "main =\n  " ^ string_of_cexp p.main ^ "\n"