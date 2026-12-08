open Ast
open Ast_typed
open Environment

let type_bin_op op t1 t2 =
  match op, t1, t2 with
  | (Add | Sub | Mul | Div | Mod), TInt, TInt -> TInt
  | (And | Or), TBool, TBool -> TBool
  | (Eq | Ne), TInt, TInt -> TBool
  | (Eq | Ne), TBool, TBool -> TBool
  | (Lt | Le | Gt | Ge), TInt, TInt -> TBool
  | _ ->
      let expected = match op with
        | Add | Sub | Mul | Div | Mod | Lt | Le | Gt | Ge -> "int and int"
        | And | Or -> "bool and bool"
        | Eq | Ne -> "two ints or two bools"
      in
      failwith (Printf.sprintf "%s expects %s, found %s and %s"
        (Parser_utils.unparse_bin_op op) expected
        (Parser_utils.string_of_btype t1) (Parser_utils.string_of_btype t2))

let type_un_op op t =
  match op, t with
  | Neg, TInt -> TInt
  | Not, TBool -> TBool
  | _ ->
      let expected = match op with Neg -> "int" | Not -> "bool" in
      failwith (Printf.sprintf "%s expects %s, found %s"
        (String.trim (Parser_utils.unparse_un_op op)) expected
        (Parser_utils.string_of_btype t))

(* A record can't have the same label twice, in a value or in a type.
   After sorting, two equal labels are next to each other. *)
let check_labels labels =
  let rec go = function
    | a :: (b :: _ as rest) ->
      if a = b then failwith ("duplicate label " ^ a ^ " in record");
      go rest
    | _ -> ()
  in
  go (List.sort compare labels)

(* Annotations written by the programmer: check every record type in them. *)
let rec check_type = function
  | TInt | TBool -> ()
  | TArrow (a, b) -> check_type a; check_type b
  | TRecord fields ->
    check_labels (List.map fst fields);
    List.iter (fun (_, t) -> check_type t) fields

let rec type_synth env = function
  | Ast.Num n -> Ast_typed.Num n

  | Ast.Bool b -> Ast_typed.Bool b

  | Ast.Id sym -> 
    let t = lookup_opt sym env in
    (match t with
    | Some t -> Ast_typed.Id (sym, t)
    | None -> failwith ("Unbound identifier: " ^ (Symbols.string_of_symbol sym)))

  | Ast.BinOp (op, e1, e2) -> 
      let et1 = type_synth env e1 in 
      let et2 = type_synth env e2 in 
      Ast_typed.BinOp (op, et1, et2, type_bin_op op (type_of et1) (type_of et2))

  | Ast.UnOp (op, e) -> let e = type_synth env e in Ast_typed.UnOp (op, e, type_un_op op (type_of e))

  | Ast.Let (sym, e1, e2) -> 
      let et1 = type_synth env e1 in
      let new_env = add_binding sym (type_of et1) (begin_scope env) in 
      let et2 = type_synth new_env e2 in 
      Ast_typed.Let (sym, et1, et2, type_of et2)

  | Ast.If (e1, e2, e3) -> 
      let et1 = type_synth env e1 in 
      let et2 = type_synth env e2 in 
      let et3 = type_synth env e3 in
      if type_of et1 <> TBool then failwith ("if condition must be bool, found " ^ Parser_utils.string_of_btype (type_of et1));
      if type_of et2 <> type_of et3 then failwith ("if branches have different types: " ^ Parser_utils.string_of_btype (type_of et2) ^ " and " ^ Parser_utils.string_of_btype (type_of et3));
      Ast_typed.If (et1, et2, et3, type_of et2)

  | Ast.Fun(s, t, e) -> 
    check_type t;
    let new_env = add_binding s t (begin_scope env) in
      let et = type_synth new_env e in
      Ast_typed.Fun (s, t, et, TArrow(t, type_of et))

  | Ast.LetRec (defs, e) ->
  let env_f = List.fold_left (fun acc (f, _, t_arg, t_ret, _) -> add_binding f (TArrow(t_arg, t_ret)) acc) (begin_scope env) defs in
  let tdefs = List.map (fun (f, x, tx, tr, body) ->
      check_type tx; check_type tr;
      let tb = type_synth (add_binding x tx (begin_scope env_f)) body in
      if type_of tb <> tr then failwith ("Type mismatch for function " ^ Symbols.string_of_symbol f ^ ": expected " ^ Parser_utils.string_of_btype tr ^ ", found " ^ Parser_utils.string_of_btype (type_of tb));
      (f, x, tx, tr, tb)) defs in
  let te = type_synth env_f e in
  Ast_typed.LetRec (tdefs, te, type_of te)

  | Ast.Record fields ->
    check_labels (List.map fst fields);
    let tfields = List.map (fun (l, e) -> (l, type_synth env e)) fields in
    let t = t_record (List.map (fun (l, te) -> (l, type_of te)) tfields) in
    Ast_typed.Record (tfields, t)

  | Ast.Field (e, l) ->
    let te = type_synth env e in
    (match type_of te with
     | TRecord fields ->
       (match List.assoc_opt l fields with
        | Some t -> Ast_typed.Field (te, l, t)
        | None -> failwith ("record of type " ^ Parser_utils.string_of_btype (type_of te) ^ " has no field " ^ l))
     | t -> failwith ("field access ." ^ l ^ " on a non-record type: " ^ Parser_utils.string_of_btype t))

  | Ast.App (e1, e2) -> 
    let et1 = type_synth env e1 in
    let et2 = type_synth env e2 in
    match type_of et1 with
    | TArrow(t_arg, t_ret) ->
      if t_arg <> type_of et2 then failwith ("function argument type mismatch: expected " ^ Parser_utils.string_of_btype t_arg ^ ", found " ^ Parser_utils.string_of_btype (type_of et2));
      Ast_typed.App (et1, et2, t_ret)
    | _ -> failwith ("attempting to apply a non-function type: " ^ Parser_utils.string_of_btype (type_of et1))

let type_synth ast = type_synth empty ast (* overrides the previous definition *)