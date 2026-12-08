open Ast
open Symbols
open Environment
open Parser_utils

type value = 
  | Int of int
  | Bool of bool
  | Closure of symbol * ast * value env ref
  | RecordV of (string * value) list   (* sorted by label, like its type *)
  | ListV of value list                 (* E5: [v1; ...; vn] *)

(* Integers are 32-bit: [wrap32 n] keeps the low 32 bits of [n],
   sign-extended, as the hardware does on overflow. Operands are always
   32-bit and OCaml's int has 63 bits, so a result computed with int is
   exact before it is wrapped. *)
let wrap32 n = Int32.to_int (Int32.of_int n)

let value_from_int n = Int (wrap32 n)
let value_from_bool b = Bool b

let int_from_value = function 
  | Int n -> n
  | _ -> failwith "Expected an integer value"

let bool_from_value = function
  | Bool b -> b
  | _ -> failwith "Expected a boolean value"

let rec string_of_value = function
  | Int n -> string_of_int n
  | Bool b -> string_of_bool b
  | Closure (id,e,_) -> "<fun>"
  | RecordV fields ->
    let parts = List.map (fun (l, v) -> l ^ " = " ^ string_of_value v) fields in
    "{" ^ String.concat ", " parts ^ "}"
  | ListV vs -> "[" ^ String.concat ", " (List.map string_of_value vs) ^ "]"


let native_eval_un_op op v =
  match op with
  | Neg -> value_from_int (- (int_from_value v))
  | Not -> value_from_bool (not (bool_from_value v))

let rec eval env = function
  | Num n -> value_from_int n

  | Bool b -> value_from_bool b

  | Id id -> lookup id env

  | BinOp (And, e1, e2) -> 
    let v1 = eval env e1 in
    if not (bool_from_value v1) then v1 else eval env e2

  | BinOp (Or, e1, e2) -> 
    let v1 = eval env e1 in
    if bool_from_value v1 then v1 else eval env e2

  | BinOp (op, e1, e2) -> 
    let v1 = eval env e1 in
    let v2 = eval env e2 in
    native_eval_bin_op op v1 v2

  | UnOp (op, e) -> native_eval_un_op op (eval env e)

  | Let (id, e1, e2) -> 
      let v1 = eval env e1 in
      let new_env = add_binding id v1 (begin_scope env) in
      eval new_env e2

  | If (e1, e2, e3) -> 
    let v1 = eval env e1 in
    if bool_from_value v1 then eval env e2 else eval env e3

  | Fun (id, _, e) -> Closure (id, e, ref env)

  
  | LetRec (defs, e) ->
  let cells = List.map (fun (f, x, _, _, body) -> (f, x, body, ref empty)) defs in
  let env' = List.fold_left (fun acc (f, x, body, cell) -> add_binding f (Closure (x, body, cell)) acc) (begin_scope env) cells in
  List.iter (fun (_, _, _, cell) -> cell := env') cells;
  eval env' e

  | Record fields ->
    (* evaluate in source order (effects happen left to right), then sort *)
    let vs = List.map (fun (l, e) -> (l, eval env e)) fields in
    RecordV (List.sort (fun (a, _) (b, _) -> compare a b) vs)

  | Field (e, l) ->
    (match eval env e with
     | RecordV fields -> List.assoc l fields
     | _ -> failwith "Expected a record")

  | Nil -> ListV []

  | Cons (e1, e2) ->
    let v1 = eval env e1 in             (* head first, then tail *)
    (match eval env e2 with
     | ListV vs -> ListV (v1 :: vs)
     | _ -> failwith "Expected a list")

  | Match (e, e1, x, xs, e2) ->
    (match eval env e with
     | ListV [] -> eval env e1
     | ListV (v :: rest) ->
       let env2 = add_binding xs (ListV rest) (add_binding x v (begin_scope env)) in
       eval env2 e2
     | _ -> failwith "Expected a list")

  | Ascribe (e, _) -> eval env e

  | App (e1, e2) -> 
    let v1 = eval env e1 in
    let v2 = eval env e2 in
    match v1 with
    | Closure (id, e, closure_env) ->
      let new_env = add_binding id v2 (begin_scope !closure_env) in
      eval new_env e
    | _ -> failwith "Expected a closure"

and native_eval_bin_op op v1 v2 =
  match op with
  | Add -> value_from_int (int_from_value v1 + int_from_value v2)
  | Sub -> value_from_int (int_from_value v1 - int_from_value v2)
  | Mul -> value_from_int (int_from_value v1 * int_from_value v2)
  | Div -> value_from_int (int_from_value v1 / int_from_value v2)
  | Mod -> value_from_int (int_from_value v1 mod int_from_value v2)
  | And -> assert false (* Short-circuiting handled in eval *)
  | Or -> assert false (* Short-circuiting handled in eval *)
  | Eq -> value_from_bool (v1 = v2)
  | Ne -> value_from_bool (v1 <> v2)
  | (Lt|Le|Gt|Ge) -> begin match v1, v2 with
    | Int n1, Int n2 -> (match op with
      | Lt -> value_from_bool (n1 < n2)
      | Le -> value_from_bool (n1 <= n2)
      | Gt -> value_from_bool (n1 > n2)
      | Ge -> value_from_bool (n1 >= n2)
      | _ -> assert false)
    | Bool b1, Bool b2 -> (match op with
      | Lt -> value_from_bool (b1 < b2)
      | Le -> value_from_bool (b1 <= b2)
      | Gt -> value_from_bool (b1 > b2)
      | Ge -> value_from_bool (b1 >= b2)
      | _ -> assert false)
    | _ -> failwith "Unsupported binary operator for non matching types"
  end

let eval = eval Environment.empty
