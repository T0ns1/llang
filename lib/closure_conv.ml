(* Closure conversion *)

open Ast_typed

(* [union a b]: the variables of [a], then those of [b] that are not already in [a].
   The order is kept, because it becomes the layout of the closure's environment. *)
let union a b =
  a @ List.filter (fun (y, _) -> not (List.mem_assoc y a)) b

let remove x l =
  List.filter (fun (y, _) -> y <> x) l

(* [remove_names names l]: [l] without the variables named in [names]. *)
let remove_names names l =
  List.filter (fun (y, _) -> not (List.mem y names)) l

(* E7: the free variables of the definitions of a [let rec] group, each one
   without its own parameter, all together. The names of the group are still
   in it; the callers decide what to do with them. *)
let rec free_vars_defs defs =
  List.fold_left
    (fun acc (_, x, _, _, body) -> union acc (remove x (free_vars body)))
    [] defs

and free_vars = function
  | Num _ | Bool _ -> []
  | Id (x, t) -> [ (x, t) ]
  | BinOp (_, e1, e2, _) -> union (free_vars e1) (free_vars e2)
  | UnOp (_, e, _) -> free_vars e
  | If (c, a, b, _) -> union (free_vars c) (union (free_vars a) (free_vars b))
  | App (e1, e2, _) -> union (free_vars e1) (free_vars e2)
  | Let (x, e1, e2, _) -> union (free_vars e1) (remove x (free_vars e2))
  | LetRec (defs, e, _) ->
      (* the names f_i are bound by the let rec, so they are not free in it *)
      let names = List.map (fun (f, _, _, _, _) -> f) defs in
      remove_names names (union (free_vars_defs defs) (free_vars e))
  | Fun (x, _, body, _) -> remove x (free_vars body)
  | Record (fields, _) ->
      List.fold_left (fun acc (_, e) -> union acc (free_vars e)) [] fields
  | Field (e, _, _) -> free_vars e
  | Nil _ -> []
  | Cons (e1, e2, _) -> union (free_vars e1) (free_vars e2)
  | Match (e, e1, x, xs, e2, _) ->
      (* x and xs are bound in the second branch only *)
      union (free_vars e) (union (free_vars e1) (remove xs (remove x (free_vars e2))))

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
  | LetRec (defs, e2, t) ->
      (* E7. The whole group shares ONE environment, laid out as
           shared @ [f_1; ...; f_n]
         where [shared] is what the definitions use from outside, and the
         f_i are the group's own closures (filled in by the compiler after
         they are created: that is the cycle). *)
      let names = List.map (fun (f, _, _, _, _) -> f) defs in
      let shared = remove_names names (free_vars_defs defs) in
      let env =
        shared @ List.map (fun (f, _, tx, tr, _) -> (f, Ast.TArrow (tx, tr))) defs in
      let funs =
        List.map
          (fun (f, x, tx, tr, body) ->
            let body' = convert body in
            let id = new_fun_id () in
            hoisted := { C.id; param = (x, tx); env; body = body'; ret = tr } :: !hoisted;
            (f, id, Ast.TArrow (tx, tr)))
          defs
      in
      let e2' = convert e2 in
      C.LetRec (funs, shared, e2', t)
  | Record (fields, t) ->
      C.Record (List.map (fun (l, e) -> (l, convert e)) fields, t)
  | Field (e1, l, t) -> C.Field (convert e1, l, t)
  | Nil t -> C.Nil t
  | Cons (e1, e2, t) ->
      let e1' = convert e1 in
      let e2' = convert e2 in
      C.Cons (e1', e2', t)
  | Match (e1, a, x, xs, b, t) ->
      let e1' = convert e1 in
      let a' = convert a in
      let b' = convert b in
      C.Match (e1', a', x, xs, b', t)
  | App (f, arg, t) ->
      let f' = convert f in
      let arg' = convert arg in
      C.Apply (f', arg', t)

let convert_program e =
  hoisted := [];
  fun_count := 0;
  let main = convert e in
  { C.funs = List.rev !hoisted; main }