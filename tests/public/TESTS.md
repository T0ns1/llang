# What each test checks

L has no comments, so the purpose of each public test is described here. The features a test needs are in its `.req` file (see README.md).

## core

### ok: Programs that run

- `arith_division`: Division truncates toward zero (as in C, Java, LLVM sdiv, WebAssembly i32.div_s).
- `arith_parentheses`: Parentheses override precedence; - is left-associative.
- `arith_precedence`: * and / bind tighter than + and -.
- `arith_unary_minus`: Unary minus binds tighter than * and /.
- `bool_comparisons`: Every comparison operator.
- `bool_equality`: == also compares booleans.
- `bool_operators`: && binds tighter than ||; not is applied like a function.
- `bool_result`: A program whose result is a boolean.
- `bool_short_circuit`: && and || do not evaluate their right operand when the left one decides the result.
- `closure_apply_pos`: From the lectures: the overview example of L.
- `closure_bool_capture`: A captured boolean.
- `closure_captures_closure`: A closure whose environment holds another closure.
- `closure_chain`: Closures built from closures built from closures.
- `closure_compose`: From the lectures: closures passed as arguments and returned as results.
- `closure_compose_result`: A composed closure, called twice.
- `closure_escapes_scope`: A closure outlives the scope where its free variable was bound.
- `closure_flip`: Functions as arguments and as results, at several levels.
- `closure_free_variable`: From the lectures: f captures x = 1; the parameter x of g shadows it.
- `closure_in_if`: Which closure is called is decided at run time.
- `closure_make_adder`: Two closures of the same function, with different environments.
- `closure_many_free_vars`: A closure with several free variables.
- `closure_nested_capture`: Nested functions capture variables of every enclosing scope.
- `closure_predicate`: Closures returning booleans.
- `closure_reused`: The same closure applied several times.
- `closure_static_scope`: Static scoping: f uses the x visible where f was defined, not where it is called.
- `fun_curried`: A curried function of two arguments.
- `fun_higher_order_arg`: A function passed as an argument.
- `fun_identity`: Applying a function literal.
- `fun_let_in_body`: Local bindings inside a function body.
- `fun_partial_application`: Partially applying a curried function gives a function.
- `fun_value`: A program whose result is a function prints <fun>.
- `fun_value_higher_order`: The type of a higher-order function: (int -> int) -> int.
- `if_nested`: else if chains.
- `let_not_recursive`: A plain let is not recursive: inside the second f, f is the first one.
- `let_scope`: A binding is visible only in its body.
- `let_shadowing`: An inner binding shadows an outer one.

### type-errors: Programs that must be rejected

- `add_bool`: + needs integers.
- `and_int`: && needs booleans.
- `apply_non_function`: Only functions can be applied.
- `arg_type_mismatch`: The argument type must match the parameter type.
- `compare_bools`: < compares integers only.
- `eq_functions`: == is not defined on functions.
- `eq_mixed`: == needs two values of the same type.
- `higher_order_mismatch`: bool -> bool is not int -> int.
- `if_branches_differ`: Both branches of if must have the same type.
- `if_cond_int`: The condition of if must be a boolean.
- `neg_bool`: Unary minus needs an integer.
- `not_int`: not needs a boolean.
- `partial_application_misuse`: add 1 is a function, not an int.
- `result_misuse`: f returns an int, used as a boolean.
- `scope_fun_param`: A parameter is out of scope outside its function.
- `scope_let`: x is out of scope after its let.
- `second_arg_mismatch`: The second argument has the wrong type.
- `too_many_args`: f takes one argument and returns an int, which cannot be applied.
- `unbound_var`: y is not declared.

### runtime-errors: Programs that stop with a runtime error

- `div_by_zero`: Division by zero is a runtime error.
- `div_by_zero_argument`: Call by value: the argument is evaluated before the call, even if unused.
- `div_by_zero_in_closure`: The error happens inside a closure.
- `div_by_zero_unused`: Evaluation is strict: x is evaluated even though it is never used.

## E1-references

### ok: Programs that run

- `ref_accumulator`: A generator of accumulators, each with its own hidden state.
- `ref_alias`: Two names for the same cell (aliasing).
- `ref_basic`: Create, read and update a reference.
- `ref_bool`: A boolean cell.
- `ref_captured_not_copied`: A closure captures the cell, not its contents at creation time.
- `ref_counter_make`: Each call to make creates a fresh cell, captured by the returned closure.
- `ref_counter_shared`: Two closures sharing one cell.
- `ref_holding_closure`: A reference holding a function.
- `ref_of_ref`: From the lectures: a reference to a reference.
- `ref_swap`: A function that updates the cells it receives.
- `seq_value`: A sequence evaluates to its last expression; the others are discarded.
- `unit_result`: A program whose value is () prints nothing.
- `unit_value`: () is a value; sequences can be parenthesised.

### type-errors: Programs that must be rejected

- `assign_non_ref`: x is an int, not a reference.
- `assign_type_mismatch`: The assigned value must have the type of the cell's contents.
- `deref_int`: Only references can be dereferenced.
- `ref_annotation_mismatch`: new 1 has type ref int, not ref bool.
- `ref_arith`: A reference is not an int; dereference it first.
- `unit_arith`: () is not an int.

## E2-imperative

### ok: Programs that run

- `countdown`: Counting down.
- `factorial_loop`: Factorial with a loop.
- `fibonacci_print`: The first ten Fibonacci numbers, one per line.
- `if_one_armed`: The branch of a one-armed if does not extend over ;.
- `loop_creates_closures`: Each iteration creates a closure capturing that iteration's k.
- `nested_loops`: Nested loops: sum of i * j for i, j in 1..3.
- `print_bool_expression`: Printing booleans; the final print has no newline.
- `print_in_function`: A function that prints.
- `print_sequence`: print writes no newline; println does.
- `print_then_result`: Output from println, then the program's value.
- `while_flag`: A loop controlled by a boolean cell: the first n with n * n > 50.
- `while_sum`: The example from the project statement.
- `while_zero_iterations`: A loop whose condition is false from the start.

### type-errors: Programs that must be rejected

- `if_one_armed_int`: The branch of a one-armed if must have type unit.
- `print_function`: print accepts int and bool only.
- `print_unit`: print accepts int and bool only.
- `while_body_int`: The body of while must have type unit.
- `while_cond_int`: The condition of while must be a boolean.

### runtime-errors: Programs that stop with a runtime error

- `print_then_div_by_zero`: Output printed before a runtime error must appear.

## E3-tuples

### ok: Programs that run

- `pair_basic`: From the lectures: a pair and its projections.
- `pair_equal_components`: Comparing the components of a pair.
- `tuple_annotated`: A tuple type in a parameter annotation, with a function component.
- `tuple_captured`: A closure capturing a tuple.
- `tuple_destructure`: The example from the project statement: a tuple holding a closure.
- `tuple_nested`: Tuples inside tuples.
- `tuple_of_functions`: A pair of closures.
- `tuple_parameter`: A tuple-typed parameter and result.
- `tuple_rebind`: The right-hand side is evaluated before the names are rebound.
- `tuple_returned`: A function returning two results.

### type-errors: Programs that must be rejected

- `component_misuse`: fst p is an int.
- `destructure_arity`: The pattern has two names, the tuple three components.
- `fst_not_pair`: fst needs a pair.
- `fst_triple`: fst and snd work on pairs only.
- `tuple_annotation_mismatch`: (1, true) is not an int * int.

## E4-records

### ok: Programs that run

- `record_annotated`: A record type in a parameter annotation.
- `record_basic`: The example from the project statement.
- `record_bool_field`: From the lectures: a record with an int and a bool.
- `record_captured`: A closure capturing a record.
- `record_field_order`: Field order does not matter: {y : int, x : int} is {x : int, y : int}.
- `record_literal_access`: Field access directly on a record literal.
- `record_nested`: A record inside a record; chained field access.
- `record_of_closures`: A record of closures sharing an environment, like an object.
- `record_returned`: A function building a record.

### type-errors: Programs that must be rejected

- `argument_missing_field`: The argument has no field x.
- `contravariance`: A function needing {x, y} cannot be used where one taking any {x} is expected.
- `duplicate_label`: Labels in a record must be distinct.
- `field_of_int`: Only records have fields.
- `field_type_mismatch`: r.x is a bool.
- `field_wrong_type`: Field y has type bool, not int.
- `missing_field`: The record has no field y.
- `no_depth_subtyping`: No depth subtyping: field p has type {x : int, y : int}, not {x : int}.
- `no_function_subtyping`: No subtyping between function types: {x : int} -> int is not {x : int, y : int} -> int.
- `no_join_of_records`: The branches of an if must have the same record type: without subtyping there is no common type.
- `no_width_subtyping`: No width subtyping: {x : int, y : int} is not a {x : int}.

## E5-lists

### ok: Programs that run

- `list_all`: A list of booleans.
- `list_cons`: Building a list with ::; nested matches need parentheses.
- `list_empty`: An annotated empty list; arms in either order.
- `list_filter`: Keep the even numbers, then add them.
- `list_length`: Length of a list of booleans.
- `list_map`: map, then sum: 1 + 4 + 9.
- `list_match`: Matching a list literal.
- `list_of_closures`: A list of closures applied in order: ((10 + 1) * 2) - 3.
- `list_of_lists`: Total length of a list of lists.
- `list_reverse`: Reverse with an accumulator, then read the digits back as a number.
- `list_sum`: The example from the project statement.
- `list_while`: Walking a list with a loop instead of recursion.

### type-errors: Programs that must be rejected

- `annotation_mismatch`: [1] is not a list bool.
- `cons_mismatch`: A bool cannot be added to a list int.
- `heterogeneous`: All elements of a list have the same type.
- `match_arms_differ`: Both arms of a match have the same type.
- `match_missing_arm`: The match does not handle the empty list.
- `match_not_list`: Only lists match list patterns.
- `tail_misuse`: xs is a list, not an int.

## E6-arrays

### ok: Programs that run

- `array_alias`: Arrays are shared, not copied.
- `array_bool`: An array of booleans.
- `array_captured`: A closure that writes into a captured array.
- `array_empty`: An array of size 0.
- `array_literal`: The example from the project statement.
- `array_loop`: Fill an array of squares with a loop.
- `array_make`: array(n, v) creates n copies of v.
- `array_of_arrays`: Arrays of arrays.
- `array_of_closures`: An array of closures.
- `array_sum_recursive`: Sum an array with a recursive function.
- `array_unit_result`: An update returns (), which prints nothing.

### type-errors: Programs that must be rejected

- `heterogeneous`: All elements of an array have the same type.
- `index_bool`: Indices are integers.
- `length_not_array`: length needs an array.
- `size_bool`: The size of an array is an integer.
- `update_mismatch`: The array holds ints.

### runtime-errors: Programs that stop with a runtime error

- `index_negative`: Negative indices are out of bounds.
- `index_too_large`: Valid indices are 0, 1 and 2.
- `negative_size`: An array cannot have a negative size.
- `out_of_bounds_after_output`: The first two lines are printed before the error.
- `update_out_of_bounds`: Updates are bounds-checked too.

## E7-recursion

### ok: Programs that run

- `ackermann`: Nested recursive calls.
- `divide_and_conquer`: Sum of 1..1000, splitting the range in halves (shallow recursion).
- `even_odd`: Mutual recursion.
- `factorial`: The example from the project statement.
- `fibonacci`: Two recursive calls per call.
- `gcd`: A curried recursive function; the return type is a function type.
- `mutual_three`: Three mutually recursive functions: n mod 3, by counting down.
- `rec_bool`: A recursive predicate.
- `rec_captures`: A recursive closure that also captures an outer variable.
- `rec_higher_order`: Apply f n times.
- `rec_local`: A recursive function defined inside another function and returned.
- `rec_returns_closure`: A recursive function that builds closures: power 5 is fun x -> x^5.
- `rec_shadows`: Inside its body, the recursive f refers to itself, not to the outer f.
- `rec_value`: A recursive function as the program's result.

### type-errors: Programs that must be rejected

- `mutual_mismatch`: odd returns an int, but even uses it as a bool.
- `rec_not_function`: let rec only defines functions.
- `rec_scope`: f is not visible outside its let rec.
- `recursive_call_mismatch`: The recursive call passes a bool.
- `return_mismatch`: The body returns an int, not the declared bool.

## E8-variants

### ok: Programs that run

- `arm_order`: Arms may come in any order.
- `bool_payload`: A comparison as payload needs parentheses.
- `closure_payload`: A closure as a payload (in parentheses).
- `enumeration`: A variant with unit payloads behaves like an enumeration.
- `option_default`: Injections passed as arguments need parentheses.
- `safe_div`: The example from the project statement.
- `safe_div_some`: The other branch.
- `state_machine`: A recursive function over a variant: count the steps until Stop.
- `tuple_payload`: Shapes with tuple payloads (areas with pi taken as 3).
- `variant_captured`: A closure capturing a variant value.

### type-errors: Programs that must be rejected

- `arms_differ`: Both arms must have the same type.
- `extra_arm`: Other is not a label of the scrutinee's type.
- `non_exhaustive`: The match does not handle None.
- `payload_mismatch`: Some carries an int.
- `payload_misuse`: The payload of None is (), not an int.
- `unknown_label`: Foo is not a label of the variant type.

## E9-inference

### ok: Programs that run

- `bidir_ascription`: Ascription switches to checking mode.
- `bidir_curried`: Curried, annotated once.
- `bidir_higher_order`: Checking propagates into nested functions and arguments.
- `bidir_if_branches`: Both branches are checked against the expected function type.
- `bidir_lambda_argument`: A function argument is checked against the parameter type.
- `bidir_let_annotation`: The annotation on the let gives the parameter its type.
- `bidir_let_body`: The body of a let is checked against the expected type.
- `hm_compose`: compose is generalised and used at int -> bool and at int -> int.
- `hm_const`: k ignores its second argument, whatever its type.
- `hm_identity`: The example from the project statement: id is used at two types.
- `hm_let_rec`: let rec without annotations.
- `hm_list_length`: A polymorphic recursive function on lists; [] needs no annotation here.
- `hm_no_annotations`: No annotations anywhere.
- `hm_ref`: The parameter u is inferred to be unit.
- `hm_tuples`: swap is used at int * bool and at bool * int.
- `hm_twice`: twice at int and at bool.

### type-errors: Programs that must be rejected

- `annotation_body_mismatch`: x is an int, so x && true is ill-typed.
- `ascription_mismatch`: x + 1 forces x to be an int, not a bool.
- `hm_branches`: id is polymorphic, but the two branches still differ.
- `hm_lambda_monomorphic`: A lambda-bound f is not polymorphic: f true and f 1 clash.
- `hm_occurs`: g g fails the occurs check even when f is never called.
- `hm_value_restriction`: new (fun x -> x) is not a value, so r is not generalised (otherwise unsound).
- `self_application`: x x has no simple type (occurs check).

## E10-jit

### ok: Programs that run

- `bench_ackermann`: Benchmark: about 170,000 calls with deeper recursion.
- `bench_fib`: Benchmark: about 630,000 calls of one small recursive function.
- `bench_higher_order`: Benchmark: a hot recursive function calling a closure it receives.
- `bench_loop`: Benchmark: a hot loop calling a closure 300,000 times.
- `bench_nested_loops`: Benchmark: nested loops; counts pairs (i, j) in 0..499 with i * j divisible by 3.

## E11-optimizations

### ok: Programs that run

- `branch_folding`: The condition is constant; the else branch is never evaluated.
- `common_subexpressions`: a * b + 1 and a * b are computed several times.
- `constant_folding`: Everything here is known at compile time.
- `copy_propagation`: b and c are copies of a.
- `dead_code`: unused and f are never used and have no effects.
- `inline_known_call`: The example from the project statement: f is known, so it can be inlined.
- `keep_assignment`: The dead binding holds an assignment that must still happen.
- `keep_print`: unused is dead, but computing it prints: the call must stay.
- `known_closures`: f and g never escape: no closure needs to be allocated.
- `loop_invariant`: k is constant inside the loop.
- `no_cse_across_assignment`: The two !r are not the same value: there is an assignment in between.

### runtime-errors: Programs that stop with a runtime error

- `fold_division_by_zero`: Constant propagation finds 10 / 0: the error must still happen at run time.
- `inline_division_by_zero`: Inlining f must keep the division, even though its result is unused.
- `live_branch`: f true folds to 1, but f false still divides by zero.

## E12-gc

### ok: Programs that run

- `arrays`: Allocates 10,000 arrays of 100 elements, keeping none of them.
- `closures_loop`: Allocates a cell and a closure on every iteration; all of it is garbage at once.
- `closures_recursive`: Allocates a closure at each of 200,000 leaves of a shallow recursion.
- `lists`: Builds 2,000 lists of 100 elements and drops each one after summing it.
- `live_data_survives`: A chain of 1,000 closures stays reachable while lots of garbage is collected.
- `recursive_closures_cycles`: Each leaf creates a recursive closure, which points to itself: reference counting alone never frees these cycles.

## combined

### ok: Programs that run

- `array_of_records`: An array of records.
- `fib_pairs`: A recursive function returning a pair.
- `list_built_in_loop`: Build a list in one loop, print it in another.
- `list_of_options`: A list of variants: add up the Some values.
- `list_of_pairs`: A list of tuples.
- `memo_fib`: Memoised Fibonacci: a recursive closure that captures an array.
- `object_with_state`: An object: a record of closures sharing a hidden cell.
- `record_with_variant`: A record with a variant field.
- `refs_in_tuple`: A tuple of references: updating through one name is visible through the other.
