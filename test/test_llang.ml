open OUnit2
open Llang.Ast
open Llang.Symbols
open Llang.Parser_utils
open Llang.Interpreter

(* Mainly AI generated tests *)

let test_parses_a_single_number _ =
  assert_equal (Num 3) (parse_string "3")

let test_parses_addition _ =
  assert_equal (BinOp (Add, Num 3, Num 4)) (parse_string "3 + 4")

let test_parses_precedence _ =
  assert_equal
    (BinOp (Add, Num 3, BinOp (Mul, Num 4, Num 2)))
    (parse_string "3 + 4 * 2")

let test_parses_parentheses _ =
  assert_equal
    (BinOp (Mul, BinOp (Add, Num 3, Num 4), Num 2))
    (parse_string "(3 + 4) * 2")

let test_parses_unary_minus _ =
  assert_equal (UnOp (Neg, Num 3)) (parse_string "-3")

let test_parses_subtraction_and_division _ =
  assert_equal
    (BinOp (Div, BinOp (Sub, Num 10, Num 4), Num 2))
    (parse_string "(10 - 4) / 2")

(* unparse_ast puts parentheses around every operation, so the printed form
   shows exactly how the parser grouped the program. *)
let test_unparses_back_to_a_readable_expression _ =
  assert_equal ~printer:Fun.id "(3 + (4 * (2 - 1)))" (unparse_ast (parse_string "3 + 4 * (2 - 1)"))

let test_raises_on_invalid_syntax _ =
  assert_raises (Failure "Parse error at line 1, column 3") (fun () ->
      parse_string "3 +")

let test_evaluates_a_single_number _ =
  assert_equal (Int 3) (eval (Num 3))

let test_evaluates_addition _ =
  assert_equal (Int 7) (eval (parse_string "3 + 4"))

let test_evaluates_precedence _ =
  assert_equal (Int 11) (eval (parse_string "3 + 4 * 2"))

let test_evaluates_parentheses _ =
  assert_equal (Int 14) (eval (parse_string "(3 + 4) * 2"))

let test_evaluates_unary_minus _ =
  assert_equal (Int (-3)) (eval (parse_string "-3"))

let test_evaluates_subtraction_and_division _ =
  assert_equal (Int 3) (eval (parse_string "(10 - 4) / 2"))

let test_evaluates_nested_unary_minus _ =
  assert_equal (Int 3) (eval (parse_string "- -3"))

let test_evaluates_a_boolean_literal _ =
  assert_equal (Bool true) (eval (parse_string "true"))

let test_evaluates_logical_and _ =
  assert_equal (Bool false) (eval (parse_string "true && false"))

let test_evaluates_logical_or _ =
  assert_equal (Bool true) (eval (parse_string "false || true"))

let test_evaluates_logical_not _ =
  assert_equal (Bool false) (eval (parse_string "not true"))

let test_evaluates_an_if_expression _ =
  assert_equal (Int 3) (eval (parse_string "if true then 3 else 4"))

let test_parses_equality _ =
  assert_equal (BinOp (Eq, Num 3, Num 4)) (parse_string "3 == 4")

let test_parses_inequality _ =
  assert_equal (BinOp (Ne, Num 3, Num 4)) (parse_string "3 != 4")

let test_parses_less_than _ =
  assert_equal (BinOp (Lt, Num 3, Num 4)) (parse_string "3 < 4")

let test_parses_less_than_or_equal _ =
  assert_equal (BinOp (Le, Num 3, Num 4)) (parse_string "3 <= 4")

let test_parses_greater_than _ =
  assert_equal (BinOp (Gt, Num 3, Num 4)) (parse_string "3 > 4")

let test_parses_greater_than_or_equal _ =
  assert_equal (BinOp (Ge, Num 3, Num 4)) (parse_string "3 >= 4")


let test_evaluates_equality_true _ =
  assert_equal (Bool true) (eval (parse_string "3 == 3"))

let test_evaluates_equality_false _ =
  assert_equal (Bool false) (eval (parse_string "3 == 4"))

let test_evaluates_inequality _ =
  assert_equal (Bool true) (eval (parse_string "3 != 4"))

let test_evaluates_less_than _ =
  assert_equal (Bool true) (eval (parse_string "3 < 4"))

let test_evaluates_less_than_or_equal _ =
  assert_equal (Bool true) (eval (parse_string "4 <= 4"))

let test_evaluates_greater_than _ =
  assert_equal (Bool true) (eval (parse_string "5 > 4"))

let test_evaluates_greater_than_or_equal _ =
  assert_equal (Bool true) (eval (parse_string "4 >= 4"))

let test_evaluates_boolean_comparisons _ =
  assert_equal (Bool true) (eval (parse_string "false < true"))

let test_evaluates_comparison_in_condition _ =
  assert_equal (Int 1) (eval (parse_string "if 3 < 4 then 1 else 2"))

let test_evaluates_a_let_binding _ =
  assert_equal (Int 3) (eval (parse_string "let x = 3 in x"))

let test_evaluates_a_let_binding_used_in_expression _ =
  assert_equal (Int 8) (eval (parse_string "let x = 3 in x + 5"))

let test_evaluates_nested_let_bindings _ =
  assert_equal (Int 7) (eval (parse_string "let x = 3 in let y = 4 in x + y"))

let test_evaluates_shadowed_let_binding _ =
  assert_equal (Int 5) (eval (parse_string "let x = 3 in let x = 5 in x"))

let test_evaluates_let_binding_not_visible_outside_body _ =
  assert_equal (Int 8)
    (eval (parse_string "(let x = 3 in x) + (let x = 5 in x)"))

let test_evaluates_let_bound_value_in_if_condition _ =
  assert_equal (Int 1)
    (eval (parse_string "let x = true in if x then 1 else 2"))

let test_unparses_a_comparison _ =
  assert_equal ~printer:Fun.id "(3 < 4)" (unparse_ast (parse_string "3 < 4"))

let test_unparses_a_let_binding _ =
  assert_equal ~printer:Fun.id "(let x = 3 in x)" (unparse_ast (parse_string "let x = 3 in x"))

(* ---------- Module 2: front end ---------- *)

(* true when f raises Failure with a message starting with prefix *)
let fails_with_prefix prefix f =
  match f () with
  | _ -> false
  | exception Failure msg ->
      String.length msg >= String.length prefix
      && String.sub msg 0 (String.length prefix) = prefix

let assert_parse_error s =
  assert_bool ("expected a parse error for: " ^ s)
    (fails_with_prefix "Parse error" (fun () -> parse_string s))

let x = new_symbol "x"

let test_parses_modulo_like_times _ =
  assert_equal
    (BinOp (Add, Num 1, BinOp (Mod, BinOp (Mul, Num 2, Num 3), Num 4)))
    (parse_string "1 + 2 * 3 % 4")

let test_comparisons_are_non_associative _ =
  assert_parse_error "1 < 2 < 3";
  assert_parse_error "1 == 2 == 3"

let test_comparison_binds_tighter_than_and _ =
  assert_equal
    (BinOp (And, BinOp (Lt, Num 1, Num 2), Bool true))
    (parse_string "1 < 2 && true")

let test_and_binds_tighter_than_or _ =
  assert_equal
    (BinOp (Or, Bool true, BinOp (And, Bool false, Bool true)))
    (parse_string "true || false && true")

let test_not_binds_tighter_than_equality _ =
  assert_equal
    (BinOp (Eq, UnOp (Not, Bool true), Bool false))
    (parse_string "not true == false")

let test_parses_repeated_prefix_operators _ =
  assert_equal (UnOp (Neg, UnOp (Neg, Num 3))) (parse_string "- -3");
  assert_equal (UnOp (Not, UnOp (Not, Bool true))) (parse_string "not (not true)");
  (* not behaves like a function (spec 3.1): not not true would be (not not) true,
     so not only takes an atom and the unparenthesised form is a parse error *)
  assert_raises (Failure "Parse error at line 1, column 7") (fun () -> parse_string "not not true")

let test_not_needs_no_space _ =
  assert_equal (UnOp (Not, Bool true)) (parse_string "not(true)")

let test_keyword_prefixes_are_identifiers _ =
  assert_equal (Id (new_symbol "iffy")) (parse_string "iffy");
  assert_equal (Id (new_symbol "notx")) (parse_string "notx")

let test_parses_a_let _ =
  assert_equal (Let (x, Num 1, BinOp (Add, Id x, Num 1))) (parse_string "let x = 1 in x + 1")

let test_let_body_extends_right _ =
  assert_equal
    (Let (x, Num 1, BinOp (And, BinOp (Gt, Id x, Num 0), BinOp (Lt, Id x, Num 10))))
    (parse_string "let x = 1 in x > 0 && x < 10")

let test_let_in_parentheses _ =
  assert_equal (BinOp (Add, Let (x, Num 1, Id x), Num 1)) (parse_string "(let x = 1 in x) + 1")

let test_let_rhs_can_be_an_if _ =
  assert_equal
    (Let (x, If (Bool true, Num 1, Num 2), Id x))
    (parse_string "let x = if true then 1 else 2 in x")

let test_if_else_branch_extends_right _ =
  assert_equal
    (If (Bool true, Num 1, BinOp (Add, Num 2, Num 3)))
    (parse_string "if true then 1 else 2 + 3")

let test_old_syntax_is_rejected _ =
  assert_parse_error "3 = 4";
  assert_parse_error "3 <> 4"

let test_raises_on_bad_character _ =
  assert_bool "expected a lexing error"
    (fails_with_prefix "Lexing error" (fun () -> parse_string "3 @ 4"))

(* parse (unparse (parse s)) gives the same tree as parse s *)
let test_unparse_round_trips _ =
  List.iter
    (fun s ->
      let tree = parse_string s in
      assert_equal ~msg:s tree (parse_string (unparse_ast tree)))
    [ "(1 + 2) * 3"; "-(3 - 5)"; "1 - (2 - 3)"; "(let x = 1 in x) + 1";
      "(if true then 1 else 2) * 3"; "not (1 < 2)"; "- -3"; "not (not true)";
      "let x = 1 in let y = x in x + y"; "if a then b else c + 1";
      "not true == false"; "1 + 2 * 3 % 4"; "true || false && true" ]

let test_evaluates_modulo _ =
  assert_equal (Int 1) (eval (parse_string "7 % 3"));
  (* truncates toward zero, like LLVM's srem *)
  assert_equal (Int (-1)) (eval (parse_string "-7 % 2"))

let test_types_modulo _ =
  assert_equal TInt (Llang.Ast_typed.type_of (Llang.Typing.type_synth (parse_string "7 % 3")))

(* ---------- Module 3: interpreter and scope ---------- *)

let eval_s s = eval (parse_string s)

let test_and_short_circuits _ =
  assert_equal (Bool false) (eval_s "false && 1 / 0 == 0")

let test_or_short_circuits _ =
  assert_equal (Bool true) (eval_s "true || 1 / 0 == 0")

let test_and_evaluates_right_when_needed _ =
  assert_raises Division_by_zero (fun () -> eval_s "true && 1 / 0 == 0")

let test_or_evaluates_right_when_needed _ =
  assert_raises Division_by_zero (fun () -> eval_s "false || 1 / 0 == 0")

let test_and_or_truth_tables _ =
  List.iter
    (fun (s, b) -> assert_equal ~msg:s (Bool b) (eval_s s))
    [ ("true && true", true); ("true && false", false);
      ("false && true", false); ("false && false", false);
      ("true || true", true); ("true || false", true);
      ("false || true", true); ("false || false", false) ]

let test_if_skips_unused_branch _ =
  assert_equal (Int 1) (eval_s "if true then 1 else 1 / 0");
  assert_equal (Int 2) (eval_s "if false then 1 / 0 else 2")

let test_let_rhs_sees_outer_binding _ =
  (* the warm-up program: y = 2, then x = 20, so x + y = 22 *)
  assert_equal (Int 22)
    (eval_s "let x = 1 in let y = x + 1 in let x = y * 10 in x + y")

let test_if_in_let_in_if _ =
  assert_equal (Int 30)
    (eval_s "if 1 < 2 then let x = 10 in if x > 5 then x * 3 else 0 else 1")

let test_operands_evaluate_left_to_right _ =
  (* both operands fail; the left one must be reported *)
  assert_raises (Failure "Unbound identifier: y") (fun () -> eval_s "y + 1 / 0")

let test_unbound_identifier_fails _ =
  assert_raises (Failure "Unbound identifier: zz") (fun () -> eval_s "zz")

let contains_substring haystack needle =
  let hlen = String.length haystack and nlen = String.length needle in
  let rec go i =
    i + nlen <= hlen && (String.sub haystack i nlen = needle || go (i + 1))
  in
  nlen = 0 || go 0


(* ---------- Module 4: types ---------- *)

let type_s s = Llang.Ast_typed.type_of (Llang.Typing.type_synth (parse_string s))

(* the type checker fails with exactly this message (main.ml adds "Type error: ") *)
let assert_type_error msg s =
  assert_raises ~msg:s (Failure msg) (fun () -> type_s s)

let test_types_warmup_programs _ =
  List.iter
    (fun (s, t) -> assert_equal ~msg:s t (type_s s))
    [ ("let x = 1 in if x < 2 then x else 0", TInt);
      ("if true then 1 else 1 / 0", TInt);
      ("let x = 1 in let x = true in x", TBool);
      ("(if true then 1 else 2) < 3", TBool);
      ("true == (1 < 2)", TBool) ]

let test_let_shadowing_changes_type _ =
  assert_equal TBool (type_s "let x = 1 in let x = x < 2 in x");
  assert_equal TInt (type_s "let x = true in (let x = 1 in x) + (if x then 1 else 0)")

let test_type_errors_have_messages _ =
  assert_type_error "if condition must be bool, found int" "if 1 then 2 else 3";
  assert_type_error "if branches have different types: int and bool" "if true then 1 else false";
  assert_type_error "Unbound identifier: x" "x";
  assert_type_error "Unbound identifier: x" "(let x = 1 in x) + x";
  assert_type_error "+ expects int and int, found bool and int" "let x = true in x + 1";
  assert_type_error "&& expects bool and bool, found bool and int" "true && 1";
  assert_type_error "< expects int and int, found bool and bool" "true < false";
  assert_type_error "== expects two ints or two bools, found int and bool" "1 == true";
  assert_type_error "- expects int, found bool" "-true";
  assert_type_error "not expects bool, found int" "not 1"

let test_type_checker_checks_unused_branch _ =
  (* never evaluated, still rejected: the check is static *)
  assert_type_error "+ expects int and int, found int and bool" "if true then 1 else 1 + true"

(* ---------- Module 5: LLVM ---------- *)

let ir_of s = Llang.Llvm_utils.string_of_program (Llang.Typing.type_synth (parse_string s))

let assert_ir_contains s needle =
  assert_bool (Printf.sprintf "IR for %S should contain %S" s needle) (contains_substring (ir_of s) needle)

let assert_ir_lacks s needle =
  assert_bool (Printf.sprintf "IR for %S should not contain %S" s needle) (not (contains_substring (ir_of s) needle))

let test_ir_if_uses_phi _ =
  assert_ir_contains "if 1 < 2 then 10 else 20" "br i1";
  assert_ir_contains "if 1 < 2 then 10 else 20" "phi i32"

let test_ir_bool_if_uses_i1_phi _ =
  assert_ir_contains "if true then false else true" "phi i1"

let test_ir_and_short_circuits _ =
  (* the right operand must sit behind a conditional branch *)
  assert_ir_contains "false && 1 / 0 == 0" "br i1";
  assert_ir_contains "false && 1 / 0 == 0" "phi i1"

let test_ir_or_short_circuits _ =
  assert_ir_contains "true || 1 / 0 == 0" "br i1";
  assert_ir_contains "true || 1 / 0 == 0" "phi i1"

let test_ir_comparison_uses_operand_type _ =
  (* the bug in L0: comparing ints as i1 *)
  assert_ir_contains "5 == 7" "icmp eq i32";
  assert_ir_contains "true == false" "icmp eq i1"

let test_ir_let_emits_no_instruction _ =
  (* x is just the constant 1: no add, no alloca *)
  assert_ir_lacks "let x = 1 in x" "= add";
  assert_ir_lacks "let x = 1 in x" "alloca"

let test_ir_mod_uses_srem _ =
  assert_ir_contains "7 % 3" "srem i32"

let test_ir_bool_prints_text _ =
  assert_ir_contains "true" "select i1"

let test_ir_has_no_target_triple _ =
  assert_ir_lacks "1" "target triple"

(* ---------- Module 6: functions ---------- *)

let test_string_of_function_types _ =
  let check expected t = assert_equal ~printer:(fun s -> s) expected (string_of_btype t) in
  (* -> is right-associative: only an arrow on the left needs parentheses *)
  check "int -> int -> int" (TArrow (TInt, TArrow (TInt, TInt)));
  check "(int -> int) -> int" (TArrow (TArrow (TInt, TInt), TInt));
  check "(int -> bool) -> (bool -> int) -> int"
    (TArrow (TArrow (TInt, TBool), TArrow (TArrow (TBool, TInt), TInt)));
  check "((int -> int) -> int) -> int" (TArrow (TArrow (TArrow (TInt, TInt), TInt), TInt))

let test_eval_applies_a_function _ =
  assert_equal (Int 42) (eval_s "(fun (x : int) -> x + 1) 41")

let test_eval_scoping_is_static _ =
  (* f sees the x where it was written (1), not the later x = 100 *)
  assert_equal (Int 2)
    (eval_s "let x = 1 in let f = fun (y : int) -> y + x in let x = 100 in f 1");
  (* the spec's example: dynamic scoping would give 6 *)
  assert_equal (Int 5)
    (eval_s "let x = 1 in let f = fun (y : int) -> y + x in let g = fun (x : int) -> x + f x in g 2")

let test_eval_currying _ =
  assert_equal (Int 7) (eval_s "let add = fun (x : int) -> fun (y : int) -> x + y in add 3 4");
  (* partial application keeps x = 5 in the returned closure *)
  assert_equal (Int 15)
    (eval_s "let add = fun (x : int) -> fun (y : int) -> x + y in let add5 = add 5 in add5 10")

let test_eval_higher_order _ =
  assert_equal (Int 12)
    (eval_s "let twice = fun (f : int -> int) -> fun (x : int) -> f (f x) in \
               twice (twice (fun (x : int) -> x + 3)) 0");
  (* a closure chosen by an if, then applied *)
  assert_equal (Int 11)
    (eval_s "let f = if true then fun (x : int) -> x + 1 else fun (x : int) -> x * 2 in f 10")

let test_eval_function_errors _ =
  assert_raises Division_by_zero
    (fun () -> eval_s "let f = fun (d : int) -> 100 / d in f 5 + f 0");
  (* eval on its own fails cleanly on a non-function (the typer normally rejects it) *)
  assert_raises (Failure "Expected a closure") (fun () -> eval_s "3 4")

let test_functions_print_as_fun _ =
  assert_equal ~printer:(fun s -> s) "<fun>" (string_of_value (eval_s "fun (x : int) -> x"));
  assert_equal ~printer:(fun s -> s) "<fun>"
    (string_of_value (eval_s "let k = fun (x : int) -> fun (y : int) -> x in k 1"))

let test_parses_application_and_fun _ =
  let f = new_symbol "f" and g = new_symbol "g" and x = new_symbol "x" in
  (* application is left-associative *)
  assert_equal (App (App (Id f, Id g), Id x)) (parse_string "f g x");
  assert_equal (App (Id f, App (Id g, Id x))) (parse_string "f (g x)");
  (* not behaves like a function: not f x is (not f) x *)
  assert_equal (App (UnOp (Not, Id f), Id x)) (parse_string "not f x");
  (* unary minus is looser than application: - f x is -(f x) *)
  assert_equal (UnOp (Neg, App (Id f, Id x))) (parse_string "- f x");
  (* application binds tighter than * and + *)
  assert_equal (BinOp (Add, App (App (Id f, Num 3), Num 4), Num 1)) (parse_string "f 3 4 + 1");
  (* f -1 is a subtraction, not f applied to -1 *)
  assert_equal (BinOp (Sub, Id f, Num 1)) (parse_string "f -1");
  (* the body of fun extends as far right as possible *)
  assert_equal (Fun (x, TInt, BinOp (Add, Id x, Num 1))) (parse_string "fun (x : int) -> x + 1")

let test_parses_function_types _ =
  let param_type s = match parse_string s with
    | Fun (_, t, _) -> t
    | _ -> assert_failure ("not a fun: " ^ s) in
  (* -> is right-associative *)
  assert_equal (TArrow (TInt, TArrow (TInt, TInt))) (param_type "fun (f : int -> int -> int) -> f");
  assert_equal (TArrow (TArrow (TInt, TInt), TInt)) (param_type "fun (f : (int -> int) -> int) -> f");
  assert_equal (TArrow (TInt, TBool)) (param_type "fun (f : (int -> bool)) -> f")

let test_types_of_functions _ =
  List.iter
    (fun (s, t) -> assert_equal ~msg:s ~printer:string_of_btype t (type_s s))
    [ ("fun (x : int) -> x > 0", TArrow (TInt, TBool));
      ("(fun (x : int) -> x > 0) 1", TBool);
      ("fun (f : int -> int) -> f (f 1)", TArrow (TArrow (TInt, TInt), TInt));
      ("fun (x : int) -> fun (y : int) -> x + y", TArrow (TInt, TArrow (TInt, TInt)));
      ("let add = fun (x : int) -> fun (y : int) -> x + y in add 3", TArrow (TInt, TInt));
      (* both branches have the same function type *)
      ("if true then fun (x : int) -> x else fun (y : int) -> y * 2", TArrow (TInt, TInt));
      (* the parameter shadows an outer x of another type *)
      ("let x = true in fun (x : int) -> x + 1", TArrow (TInt, TInt)) ]

let test_function_type_errors _ =
  assert_type_error "attempting to apply a non-function type: int" "3 4";
  assert_type_error "function argument type mismatch: expected int, found bool"
    "(fun (x : int) -> x) true";
  assert_type_error "function argument type mismatch: expected int -> int, found bool -> int"
    "(fun (f : int -> int) -> f 1) (fun (b : bool) -> 1)";
  (* functions can't be compared *)
  assert_type_error "== expects two ints or two bools, found int -> int and int -> int"
    "let f = fun (x : int) -> x in f == f";
  assert_type_error "if branches have different types: int -> int and int -> bool"
    "if true then fun (x : int) -> x else fun (x : int) -> x > 0";
  (* the parameter is only in scope inside the body *)
  assert_type_error "Unbound identifier: x" "(fun (x : int) -> x) x"

let test_lexer_identifiers_with_underscores _ =
  assert_equal (Id (new_symbol "apply_pos")) (parse_string "apply_pos");
  assert_equal (Id (new_symbol "_x")) (parse_string "_x");
  assert_equal (Int 2) (eval_s "let _x = 1 in _x + 1")

(* ---------- Module 7: closure conversion ---------- *)

module CC = Llang.Closure_conv
module CI = Llang.Closure_ir
module T = Llang.Ast_typed

(* [fv lets body]: the free variables of [body], as names. The type checker
   rejects unbound variables, so [body] is checked inside [lets] (which bind
   them) and the free variables are taken of [body] alone, under the lets. *)
let fv lets body =
  let src = String.concat "" (List.map (fun (x, e) -> "let " ^ x ^ " = " ^ e ^ " in ") lets)
            ^ "(" ^ body ^ ")" in
  let rec under_lets n e = match n, e with
    | 0, e -> e
    | n, T.Let (_, _, e2, _) -> under_lets (n - 1) e2
    | _ -> assert_failure "expected a let" in
  let inner = under_lets (List.length lets) (Llang.Typing.type_synth (parse_string src)) in
  List.map (fun (x, _) -> string_of_symbol x) (CC.free_vars inner)

let test_free_vars _ =
  let check expected lets body =
    assert_equal ~msg:body ~printer:(String.concat ", ") expected (fv lets body) in
  let ints names = List.map (fun x -> (x, "1")) names in
  (* in order of first use, without duplicates *)
  check [ "x"; "y" ] (ints [ "x"; "y" ]) "x + y * x";
  (* the parameter is bound by the fun *)
  check [ "x" ] (ints [ "x" ]) "fun (y : int) -> x + y";
  (* z is bound by the let, w is not *)
  check [ "w" ] (ints [ "w" ]) "let z = 1 in z + w";
  (* a let binds its name only in the body: the x in x + 1 is the outer one *)
  check [ "x"; "u" ] (ints [ "x"; "u" ]) "let x = x + 1 in x + u";
  check [ "z" ] (ints [ "z" ]) "fun (x : int) -> fun (y : int) -> x + y + z";
  check [ "g" ] [ ("g", "fun (n : int) -> n") ] "fun (f : int -> int) -> f (g 1)";
  (* no free variables *)
  check [] [] "fun (x : int) -> x"

let cc s = CI.string_of_program (CC.convert_program (Llang.Typing.type_synth (parse_string s)))

let test_cc_curried_add _ =
  assert_equal ~printer:(fun s -> s)
    "f_0(env {x : int}, y : int) : int =\n\
    \  (x + y)\n\
     f_1(env {}, x : int) : int -> int =\n\
    \  closure(f_0, [x])\n\
     main =\n\
    \  (let add = closure(f_1, []) in ((add 3) 4))\n"
    (cc "let add = fun (x : int) -> fun (y : int) -> x + y in add 3 4")

let test_cc_nested_capture _ =
  (* inside f_1, a comes from f_1's env, b from a let and x from the parameter *)
  assert_equal ~printer:(fun s -> s)
    "f_0(env {a : int, b : int, x : int}, y : int) : int =\n\
    \  (((a + b) + x) + y)\n\
     f_1(env {a : int}, x : int) : int -> int =\n\
    \  (let b = 10 in closure(f_0, [a, b, x]))\n\
     main =\n\
    \  (let a = 1 in (let f = closure(f_1, [a]) in ((f 100) 1000)))\n"
    (cc "let a = 1 in let f = fun (x : int) -> let b = 10 in fun (y : int) -> a + b + x + y in f 100 1000")

let test_cc_static_scoping _ =
  (* the closure captures the x that is visible where the fun is written *)
  assert_equal ~printer:(fun s -> s)
    "f_0(env {x : int}, y : int) : int =\n\
    \  (x + y)\n\
     main =\n\
    \  (let x = 1 in (let f = closure(f_0, [x]) in (let x = 100 in (f 1))))\n"
    (cc "let x = 1 in let f = fun (y : int) -> x + y in let x = 100 in f 1")

let test_cc_hoists_every_fun _ =
  let p = CC.convert_program (Llang.Typing.type_synth (parse_string
    "let c = fun (f : int -> int) -> fun (g : int -> int) -> \
       let y = 2 in fun (x : int) -> y * f (g x) in \
     let i = let m = 2 in fun (x : int) -> x * m in \
     let j = fun (x : int) -> x + 1 in \
     let d = c i i in let e = c j j in d 2 + e 2")) in
  (* spec_compose has 5 funs: 5 hoisted functions, numbered 0..4 in order *)
  assert_equal ~printer:string_of_int 5 (List.length p.CI.funs);
  assert_equal [ 0; 1; 2; 3; 4 ] (List.map (fun f -> f.CI.id) p.CI.funs);
  (* the innermost fun captures y, f and g, in order of first use *)
  let f0 = List.hd p.CI.funs in
  assert_equal ~printer:(String.concat ", ") [ "y"; "f"; "g" ]
    (List.map (fun (x, _) -> string_of_symbol x) f0.CI.env)

let test_cc_is_repeatable _ =
  (* convert_program resets its counter: converting twice gives the same text *)
  let s = "let f = fun (x : int) -> x in f 1" in
  assert_equal ~printer:(fun s -> s) (cc s) (cc s)

(* ---------- E7: recursive definitions ---------- *)

let fact_src = "let rec fact = fun (n : int) : int -> if n == 0 then 1 else n * fact (n - 1) in fact 5"
let even_odd_src =
  "let rec even = fun (n : int) : bool -> if n == 0 then true else odd (n - 1) \
   and odd = fun (n : int) : bool -> if n == 0 then false else even (n - 1) in even 7"

let test_e7_parses _ =
  (* -p prints valid L, and it parses back to the same text *)
  let round_trip s =
    let once = unparse_ast (parse_string s) in
    assert_equal ~msg:s ~printer:Fun.id once (unparse_ast (parse_string once)) in
  assert_equal ~printer:Fun.id
    "(let rec f = fun (n : int) : int -> n in (f 1))"
    (unparse_ast (parse_string "let rec f = fun (n : int) : int -> n in f 1"));
  (match parse_string even_odd_src with
   | LetRec (defs, _) -> assert_equal ~printer:string_of_int 2 (List.length defs)
   | _ -> assert_failure "expected a LetRec");
  round_trip even_odd_src;
  (* a function return type must be parenthesised, also when printed *)
  round_trip "let rec f = fun (n : int) : (int -> int) -> fun (x : int) -> x in f 1 2";
  assert_parse_error "let rec f = fun (n : int) : int -> int -> fun (x : int) -> x in f";
  (* the return type is required *)
  assert_parse_error "let rec f = fun (n : int) -> n in f 1"

let test_e7_types _ =
  List.iter
    (fun (s, t) -> assert_equal ~msg:s ~printer:string_of_btype t (type_s s))
    [ (fact_src, TInt);
      (even_odd_src, TBool);
      ("let rec f = fun (n : int) : int -> n in f", TArrow (TInt, TInt));
      ("let rec f = fun (n : int) : (int -> int) -> fun (x : int) -> x + n in f 1",
       TArrow (TInt, TInt)) ];
  (* the body must have the annotated return type *)
  assert_type_error "Type mismatch for function f: expected bool, found int"
    "let rec f = fun (n : int) : bool -> n + 1 in f 3";
  (* the names are visible in the bodies and in e2, but not outside *)
  assert_type_error "Unbound identifier: f"
    "(let rec f = fun (n : int) : int -> n in 1) + f 1"

let test_e7_eval _ =
  assert_equal (Int 120) (eval_s fact_src);
  assert_equal (Bool false) (eval_s even_odd_src);
  (* static scoping: g keeps the recursive f, not the later f *)
  assert_equal (Int 7)
    (eval_s "let rec f = fun (n : int) : int -> if n == 0 then 7 else f (n - 1) in \
             let g = f in let f = fun (n : int) -> 100 in g 3")

let test_e7_free_vars _ =
  let check expected lets body =
    assert_equal ~msg:body ~printer:(String.concat ", ") expected (fv lets body) in
  (* the names of the group are bound by the let rec; outer variables are free *)
  check [ "step" ] [ ("step", "1") ]
    "let rec count = fun (n : int) : int -> if n <= 0 then 0 else 1 + count (n - step) in count";
  check [] [] even_odd_src

let test_e7_closure_conversion _ =
  assert_equal ~printer:(fun s -> s)
    "f_0(env {step : int, count : int -> int}, n : int) : int =\n\
    \  (if (n <= 0) then 0 else (1 + (count (n - step))))\n\
     main =\n\
    \  (let step = 3 in (let rec count = closure(f_0) sharing [step] in (count 10)))\n"
    (cc "let step = 3 in let rec count = fun (n : int) : int -> \
         if n <= 0 then 0 else 1 + count (n - step) in count 10");
  (* mutually recursive functions share one environment *)
  let out = cc even_odd_src in
  assert_bool out (contains_substring out "f_0(env {even : int -> bool, odd : int -> bool}");
  assert_bool out (contains_substring out "f_1(env {even : int -> bool, odd : int -> bool}")

let test_e7_ir_builds_the_cycle _ =
  (* env = malloc; record = malloc; record.env = env; env.fact = record *)
  List.iter (assert_ir_contains fact_src)
    [ "%12 = call ptr @malloc(i64 8)";
      "%13 = call ptr @malloc(i64 16)";
      "store ptr %12, ptr %15";
      "%16 = getelementptr { ptr }, ptr %12, i32 0, i32 0";
      "store ptr %13, ptr %16" ]

(* ---------- E4: records ---------- *)

let diff_src =
  "let diff = fun (p : {y : int, x : int}) -> p.x - p.y in \
   diff { x = 10, y = 3 } + diff { y = 1, x = 5 }"

let test_e4_parses _ =
  let r = Id (new_symbol "r") and f = Id (new_symbol "f") in
  (* . is left-associative, and binds tighter than application *)
  assert_equal (Field (Field (r, "a"), "b")) (parse_string "r.a.b");
  assert_equal (App (f, Field (r, "x"))) (parse_string "f r.x");
  assert_equal ~printer:Fun.id "{x = 1, y = (2 + 3)}" (unparse_ast (parse_string "{ x = 1, y = 2 + 3 }"))

let test_e4_types _ =
  (* field order doesn't matter: the type is sorted *)
  assert_equal (t_record [ ("y", TInt); ("x", TInt) ]) (t_record [ ("x", TInt); ("y", TInt) ]);
  assert_equal ~printer:string_of_btype
    (TRecord [ ("x", TInt); ("y", TBool) ]) (type_s "{ y = true, x = 1 }");
  assert_equal ~printer:string_of_btype TInt (type_s diff_src);
  assert_type_error "function argument type mismatch: expected {x : int}, found {x : int, y : int}"
    "let f = fun (p : {x : int}) -> p.x in f { x = 1, y = 2 }";
  assert_type_error "record of type {x : int} has no field y" "{ x = 1 }.y";
  assert_type_error "field access .x on a non-record type: int" "let n = 1 in n.x";
  assert_type_error "duplicate label x in record" "{ x = 1, x = 2 }";
  assert_type_error "duplicate label x in record" "fun (p : {x : int, x : bool}) -> 1"

let test_e4_eval _ =
  assert_equal (Int 11) (eval_s diff_src);
  assert_equal ~printer:Fun.id "{x = 1, y = true}" (string_of_value (eval_s "{ y = true, x = 1 }"))

let test_e4_ir_uses_sorted_offsets _ =
  (* { y = 1, x = 5 }: x is stored in field 0 although it was written second *)
  List.iter (assert_ir_contains diff_src)
    [ "%17 = call ptr @malloc(i64 16)";
      "%18 = getelementptr { i32, i32 }, ptr %17, i32 0, i32 0";
      "store i32 5, ptr %18";
      "%19 = getelementptr { i32, i32 }, ptr %17, i32 0, i32 1";
      "store i32 1, ptr %19" ]

(* ---------- E5: lists ---------- *)

let sum_src =
  "let rec sum = fun (l : list int) : int -> \
   match l with [] -> 0 | x :: xs -> x + sum xs in sum [1, 2, 3, 4]"

let test_e5_parses _ =
  let one = Num 1 and two = Num 2 in
  (* [1, 2] is sugar for 1 :: 2 :: [] *)
  assert_equal (Cons (one, Cons (two, Nil))) (parse_string "[1, 2]");
  (* :: is right-associative, below + *)
  assert_equal (Cons (BinOp (Add, one, one), Cons (two, Nil))) (parse_string "1 + 1 :: 2 :: []");
  (* f [1] applies f to a list *)
  assert_equal (App (Id (new_symbol "f"), Cons (one, Nil))) (parse_string "f [1]");
  assert_equal ~printer:Fun.id "([] : list int)" (unparse_ast (parse_string "([] : list int)"));
  assert_equal ~printer:Fun.id "(match l with [] -> 0 | x :: xs -> x)"
    (unparse_ast (parse_string "match l with | [] -> 0 | x :: xs -> x"));
  assert_equal ~printer:Fun.id "list (int -> int) -> list int"
    (string_of_btype (TArrow (TList (TArrow (TInt, TInt)), TList TInt)))

let test_e5_types _ =
  List.iter
    (fun (s, t) -> assert_equal ~msg:s ~printer:string_of_btype t (type_s s))
    [ (sum_src, TInt);
      ("[1, 2]", TList TInt);
      ("([] : list bool)", TList TBool);
      ("[[1], ([] : list int)]", TList (TList TInt));
      (* [] takes its type from the other branch, the head, or the parameter *)
      ("if true then [] else [1]", TList TInt);
      ("1 :: []", TList TInt);
      ("(fun (l : list int) -> 0) []", TInt) ];
  assert_type_error "cannot infer the type of []: annotate it, as in ([] : list int)" "[]";
  assert_type_error ":: expects a list int on its right, found list bool" "[1, true]";
  assert_type_error "match expects a list, found int" "match 1 with [] -> 0 | x :: xs -> x";
  assert_type_error "match branches have different types: int and bool"
    "match [1] with [] -> 0 | x :: xs -> true";
  assert_type_error "type ascription: expected bool, found int" "(1 : bool)"

let test_e5_eval _ =
  assert_equal (Int 10) (eval_s sum_src);
  assert_equal ~printer:Fun.id "[1, 2, 3]" (string_of_value (eval_s "[1, 2, 3]"));
  assert_equal ~printer:Fun.id "[]" (string_of_value (eval_s "([] : list int)"))

let test_e5_ir _ =
  (* [7]: one cell { i32 7, ptr null }; match tests the pointer against null *)
  List.iter (assert_ir_contains "match [7] with [] -> 0 | x :: xs -> x")
    [ "%1 = call ptr @malloc(i64 16)";
      "%2 = getelementptr { i32, ptr }, ptr %1, i32 0, i32 0";
      "store i32 7, ptr %2";
      "store ptr null, ptr %3";
      "%4 = icmp eq ptr %1, null" ]

let suite =
  "llang parser suite"
  >::: [
         "parses a single number" >:: test_parses_a_single_number;
         "parses addition" >:: test_parses_addition;
         "parses multiplication before addition (precedence)"
         >:: test_parses_precedence;
         "parses parentheses" >:: test_parses_parentheses;
         "parses unary minus" >:: test_parses_unary_minus;
         "parses subtraction and division"
         >:: test_parses_subtraction_and_division;
         "unparses back to a readable expression"
         >:: test_unparses_back_to_a_readable_expression;
         "raises on invalid syntax" >:: test_raises_on_invalid_syntax;
         "evaluates a single number" >:: test_evaluates_a_single_number;
         "evaluates addition" >:: test_evaluates_addition;
         "evaluates multiplication before addition (precedence)"
         >:: test_evaluates_precedence;
         "evaluates parentheses" >:: test_evaluates_parentheses;
         "evaluates unary minus" >:: test_evaluates_unary_minus;
         "evaluates subtraction and division"
         >:: test_evaluates_subtraction_and_division;
         "evaluates nested unary minus" >:: test_evaluates_nested_unary_minus;
         "evaluates a boolean literal" >:: test_evaluates_a_boolean_literal;
         "evaluates logical and" >:: test_evaluates_logical_and;
         "evaluates logical or" >:: test_evaluates_logical_or;
         "evaluates logical not" >:: test_evaluates_logical_not;
         "evaluates an if expression" >:: test_evaluates_an_if_expression;
         "parses equality" >:: test_parses_equality;
         "parses inequality" >:: test_parses_inequality;
         "parses less than" >:: test_parses_less_than;
         "parses less than or equal" >:: test_parses_less_than_or_equal;
         "parses greater than" >:: test_parses_greater_than;
         "parses greater than or equal" >:: test_parses_greater_than_or_equal;
         "evaluates equality (true)" >:: test_evaluates_equality_true;
         "evaluates equality (false)" >:: test_evaluates_equality_false;
         "evaluates inequality" >:: test_evaluates_inequality;
         "evaluates less than" >:: test_evaluates_less_than;
         "evaluates less than or equal" >:: test_evaluates_less_than_or_equal;
         "evaluates greater than" >:: test_evaluates_greater_than;
         "evaluates greater than or equal"
         >:: test_evaluates_greater_than_or_equal;
         "evaluates boolean comparisons" >:: test_evaluates_boolean_comparisons;
         "evaluates comparison in if condition"
         >:: test_evaluates_comparison_in_condition;
         "evaluates a let binding" >:: test_evaluates_a_let_binding;
         "evaluates a let binding used in expression"
         >:: test_evaluates_a_let_binding_used_in_expression;
         "evaluates nested let bindings" >:: test_evaluates_nested_let_bindings;
         "evaluates shadowed let binding"
         >:: test_evaluates_shadowed_let_binding;
         "evaluates let binding not visible outside body"
         >:: test_evaluates_let_binding_not_visible_outside_body;
         "evaluates let bound value in if condition"
         >:: test_evaluates_let_bound_value_in_if_condition;
         "unparses a comparison" >:: test_unparses_a_comparison;
         "unparses a let binding" >:: test_unparses_a_let_binding;
         "parses % at the level of *" >:: test_parses_modulo_like_times;
         "comparisons are non-associative" >:: test_comparisons_are_non_associative;
         "comparison binds tighter than &&" >:: test_comparison_binds_tighter_than_and;
         "&& binds tighter than ||" >:: test_and_binds_tighter_than_or;
         "not binds tighter than ==" >:: test_not_binds_tighter_than_equality;
         "parses repeated prefix operators" >:: test_parses_repeated_prefix_operators;
         "not needs no space" >:: test_not_needs_no_space;
         "keyword prefixes are identifiers" >:: test_keyword_prefixes_are_identifiers;
         "parses a let" >:: test_parses_a_let;
         "let body extends right" >:: test_let_body_extends_right;
         "let in parentheses" >:: test_let_in_parentheses;
         "let right-hand side can be an if" >:: test_let_rhs_can_be_an_if;
         "if else-branch extends right" >:: test_if_else_branch_extends_right;
         "old = and <> syntax is rejected" >:: test_old_syntax_is_rejected;
         "raises a lexing error on a bad character" >:: test_raises_on_bad_character;
         "unparse round-trips" >:: test_unparse_round_trips;
         "evaluates modulo" >:: test_evaluates_modulo;
         "types modulo" >:: test_types_modulo;
         "&& short-circuits" >:: test_and_short_circuits;
         "|| short-circuits" >:: test_or_short_circuits;
         "&& evaluates the right side when needed" >:: test_and_evaluates_right_when_needed;
         "|| evaluates the right side when needed" >:: test_or_evaluates_right_when_needed;
         "&& and || truth tables" >:: test_and_or_truth_tables;
         "if skips the unused branch" >:: test_if_skips_unused_branch;
         "let right-hand side sees the outer binding" >:: test_let_rhs_sees_outer_binding;
         "if in let in if" >:: test_if_in_let_in_if;
         "operands evaluate left to right" >:: test_operands_evaluate_left_to_right;
         "unbound identifier fails" >:: test_unbound_identifier_fails;
         "types the warm-up programs" >:: test_types_warmup_programs;
         "let shadowing can change the type" >:: test_let_shadowing_changes_type;
         "type errors have clear messages" >:: test_type_errors_have_messages;
         "type checker checks the unused branch" >:: test_type_checker_checks_unused_branch;
         "IR: if uses br i1 and phi" >:: test_ir_if_uses_phi;
         "IR: bool if uses an i1 phi" >:: test_ir_bool_if_uses_i1_phi;
         "IR: && short-circuits" >:: test_ir_and_short_circuits;
         "IR: || short-circuits" >:: test_ir_or_short_circuits;
         "IR: comparison uses the operand type" >:: test_ir_comparison_uses_operand_type;
         "IR: let emits no instruction" >:: test_ir_let_emits_no_instruction;
         "IR: % uses srem" >:: test_ir_mod_uses_srem;
         "IR: bools print as text" >:: test_ir_bool_prints_text;
         "IR: no target triple" >:: test_ir_has_no_target_triple;
         "function types print with minimal parentheses" >:: test_string_of_function_types;
         "eval: applying a function" >:: test_eval_applies_a_function;
         "eval: scoping is static" >:: test_eval_scoping_is_static;
         "eval: currying and partial application" >:: test_eval_currying;
         "eval: higher-order functions" >:: test_eval_higher_order;
         "eval: errors inside and around functions" >:: test_eval_function_errors;
         "eval: functions print as <fun>" >:: test_functions_print_as_fun;
         "parse: application, not, minus and fun" >:: test_parses_application_and_fun;
         "parse: function types" >:: test_parses_function_types;
         "types of functions" >:: test_types_of_functions;
         "function type errors have clear messages" >:: test_function_type_errors;
         "identifiers can contain underscores" >:: test_lexer_identifiers_with_underscores;
         "closure conversion: free variables" >:: test_free_vars;
         "closure conversion: curried_add" >:: test_cc_curried_add;
         "closure conversion: nested_capture" >:: test_cc_nested_capture;
         "closure conversion: static scoping" >:: test_cc_static_scoping;
         "closure conversion: every fun is hoisted" >:: test_cc_hoists_every_fun;
         "closure conversion: repeatable" >:: test_cc_is_repeatable;
         "E7: parsing and printing let rec" >:: test_e7_parses;
         "E7: typing let rec" >:: test_e7_types;
         "E7: evaluating let rec" >:: test_e7_eval;
         "E7: free variables of let rec" >:: test_e7_free_vars;
         "E7: closure conversion shares one env" >:: test_e7_closure_conversion;
         "E7: the IR builds the cycle" >:: test_e7_ir_builds_the_cycle;
         "E4: parsing records and field access" >:: test_e4_parses;
         "E4: typing records" >:: test_e4_types;
         "E4: evaluating records" >:: test_e4_eval;
         "E4: the IR uses sorted offsets" >:: test_e4_ir_uses_sorted_offsets;
         "E5: parsing lists, :: and match" >:: test_e5_parses;
         "E5: typing lists and []" >:: test_e5_types;
         "E5: evaluating lists" >:: test_e5_eval;
         "E5: the IR of cons and match" >:: test_e5_ir;
       ]

let () = run_test_tt_main suite
