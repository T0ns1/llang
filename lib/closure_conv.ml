(* Closure conversion *)

open Ast_typed

(* [union a b]: the variables of [a], then those of [b] that are not already in [a].
   The order is kept, because it becomes the layout of the closure's environment. *)
let union a b =
  a @ List.filter (fun (y, _) -> not (List.mem_assoc y a)) b

let remove x l =
  List.filter (fun (y, _) -> y <> x) l

let rec free_vars = function
  | Num _ | Bool _ -> []
  | Id (x, t) -> [ (x, t) ]
  | BinOp (_, e1, e2, _) -> union (free_vars e1) (free_vars e2)
  | UnOp (_, e, _) -> free_vars e
  | If (c, a, b, _) -> union (free_vars c) (union (free_vars a) (free_vars b))
  | App (e1, e2, _) -> union (free_vars e1) (free_vars e2)
  | Let (x, e1, e2, _) -> union (free_vars e1) (remove x (free_vars e2))
  | Fun (x, _, body, _) -> remove x (free_vars body)

(* ---------- Conversion ---------- *)

module C = Closure_ir

let hoisted : C.fundef list ref = ref []

let fun_count = ref 0
let new_fun_id () = let n = !fun_count in incr fun_count; n

let rec convert e =
  match e with
  | Num n -> C.Num n
  | Bool b -> C.Bool b
  | Id (x, t) -> C.Var (x, t)
  | BinOp (op, e1, e2, t) ->
      let e1' = convert e1 in
      let e2' = convert e2 in
      C.BinOp (op, e1', e2', t)
  | UnOp (op, e1, t) -> C.UnOp (op, convert e1, t)
  | If (c, a, b, t) ->
      let c' = convert c in
      let a' = convert a in
      let b' = convert b in
      C.If (c', a', b', t)
  | Let (x, e1, e2, t) ->
      let e1' = convert e1 in
      let e2' = convert e2 in
      C.Let (x, e1', e2', t)
  | Fun (x, tx, body, t) ->
      let body' = convert body in            (* nested funs are hoisted first *)
      let env = free_vars e in               (* what this closure captures *)
      let id = new_fun_id () in
      hoisted := { C.id; param = (x, tx); env; body = body'; ret = type_of body } :: !hoisted;
      C.MakeClosure (id, env, t)
  | App (f, arg, t) ->
      let f' = convert f in
      let arg' = convert arg in
      C.Apply (f', arg', t)

let convert_program e =
  hoisted := [];
  fun_count := 0;
  let main = convert e in
  { C.funs = List.rev !hoisted; main }