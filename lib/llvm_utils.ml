open Compiler_llvm

(* How to transform LLVM to *)

let unparse_result = function 
  | IConst (x, _) -> string_of_int x
  | Register x -> string_of_register x
  | Named s -> "%"^s
  | Global s -> "@"^s
  | Null -> "null"

let string_of_op = function
  | Eq -> "eq"
  | Ne -> "ne"
  | Lt -> "slt"
  | Le -> "sle"
  | Gt -> "sgt"
  | Ge -> "sge"

let string_of_llvm_type = function
  | I32 -> "i32"
  | I1 -> "i1"
  | Ptr -> "ptr"

let string_of_struct ts =
  "{ "^String.concat ", " (List.map string_of_llvm_type ts)^" }"

let unparse_llvm_i = function 
  | Addi32 (r,p1,p2) -> string_of_register r^" = add i32 "^unparse_result p1^", "^unparse_result p2
  | Subi32 (r,p1,p2) -> string_of_register r^" = sub i32 "^unparse_result p1^", "^unparse_result p2
  | Muli32 (r,p1,p2) -> string_of_register r^" = mul i32 "^unparse_result p1^", "^unparse_result p2
  | Divi32 (r,p1,p2) -> string_of_register r^" = sdiv i32 "^unparse_result p1^", "^unparse_result p2
  | Modi32 (r,p1,p2) -> string_of_register r^" = srem i32 "^unparse_result p1^", "^unparse_result p2
  | Cmp (r, op, p1, p2, t) ->
    string_of_register r^" = icmp "^string_of_op op^" "^string_of_llvm_type t ^" "^unparse_result p1^", "^unparse_result p2
  | BrI1 (r,l1,l2) -> "br i1 "^unparse_result r^", label %"^string_of_label l1^", label %"^string_of_label l2
  | Br l -> "br label %"^string_of_label l
  | Phi (r, t, lst) ->
    let lst_str =
      List.map (fun (res, l) -> "[ "^unparse_result res^", %"^string_of_label l^" ]") lst
      |> String.concat ", "
    in
    string_of_register r^" = phi "^string_of_llvm_type t^" "^lst_str
  | Malloc (r, bytes) ->
    string_of_register r^" = call ptr @malloc(i64 "^string_of_int bytes^")"
  | Gep (r, ts, base, i) ->
    string_of_register r^" = getelementptr "^string_of_struct ts^", ptr "^unparse_result base
    ^", i32 0, i32 "^string_of_int i
  | Store (t, v, addr) ->
    "store "^string_of_llvm_type t^" "^unparse_result v^", ptr "^unparse_result addr
  | Load (r, t, addr) ->
    string_of_register r^" = load "^string_of_llvm_type t^", ptr "^unparse_result addr
  | Call (r, ret_t, fn, env, arg_t, arg) ->
    string_of_register r^" = call "^string_of_llvm_type ret_t^" "^unparse_result fn
    ^"(ptr "^unparse_result env^", "^string_of_llvm_type arg_t^" "^unparse_result arg^")"
  | Ret (t, v) -> "ret "^string_of_llvm_type t^" "^unparse_result v
  | Select (r, t, c, a, b) ->
    string_of_register r^" = select i1 "^unparse_result c^", "^string_of_llvm_type t^" "
    ^unparse_result a^", "^string_of_llvm_type t^" "^unparse_result b
  | DivZeroError r ->
    string_of_register r^" = call i32 (i32, ptr, ...) @dprintf(i32 2, ptr @.divzero)\n"^
    "  call void @exit(i32 1)\n"^
    "  unreachable"

(* No target triple or datalayout: the IR does not depend on the target,
   so clang compiles it for the machine it runs on. *)
let preamble = 
  "@.str = private unnamed_addr constant [4 x i8] c\"%d\\0A\\00\", align 1\n"^
  "@.str.s = private unnamed_addr constant [4 x i8] c\"%s\\0A\\00\", align 1\n"^
  "@.true = private unnamed_addr constant [5 x i8] c\"true\\00\", align 1\n"^
  "@.false = private unnamed_addr constant [6 x i8] c\"false\\00\", align 1\n"^
  "@.fun = private unnamed_addr constant [6 x i8] c\"<fun>\\00\", align 1\n"^
  "@.divzero = private unnamed_addr constant [33 x i8] c\"Runtime error: division by zero\\0A\\00\", align 1\n\n"

let main_header =
  "define i32 @main() {\n"

(* One printf call: [fmt] is the format global, [arg] the typed argument
   (e.g. "i32 noundef %3" or "ptr noundef @.true"). *)
let call_printf fmt arg =
  let final = new_reg () in
  "  "^string_of_register final^" = call i32 (ptr, ...) @printf(ptr noundef "^fmt^", "^arg^")\n"

(* E4. How to print a value [v] of type [t] that sits inside a record:
   its piece of the format string, the instructions that compute what it
   needs, and its printf arguments. Registers are taken in the same order
   as the instructions are emitted. *)
let rec print_parts v t =
  match t with
  | Ast.TInt -> ("%d", [], [ "i32 noundef " ^ unparse_result v ])
  | Ast.TBool ->
      let s = new_reg () in
      ("%s",
       [ "  " ^ string_of_register s ^ " = select i1 " ^ unparse_result v ^ ", ptr @.true, ptr @.false\n" ],
       [ "ptr noundef " ^ string_of_register s ])
  | Ast.TArrow _ -> ("<fun>", [], [])            (* literal text, no argument *)
  | Ast.TRecord fields ->
      let field_types = List.map (fun (_, ft) -> llvm_type_of ft) fields in
      let parts =
        List.mapi
          (fun i (lab, ft) ->
            let fv, load = load_field field_types v i (llvm_type_of ft) in
            let load_text = List.map (fun ins -> "  " ^ unparse_llvm_i ins ^ "\n") load in
            let fmt, code, args = print_parts fv ft in
            (lab ^ " = " ^ fmt, load_text @ code, args))
          fields
      in
      ("{" ^ String.concat ", " (List.map (fun (f, _, _) -> f) parts) ^ "}",
       List.concat_map (fun (_, c, _) -> c) parts,
       List.concat_map (fun (_, _, a) -> a) parts)
  | Ast.TList _ -> failwith "print_parts: lists are printed by print functions (E5)"

(* ---------- E5: printing values that contain lists ----------
   A list's length is only known at run time, so it can't be printed by one
   printf with a fixed format: it needs a loop. So every type that contains
   a list is printed by a helper function, generated on demand:
       define void @print_N(<llvm type> %v)
   prints %v without a newline. They use named registers (%v, %cur, ...),
   which are local to each function, so they don't touch the %1, %2, ...
   counter of the program. *)

(* The constant strings the helpers print: (text, global name). *)
let literals : (string * string) list ref = ref []

(* The helpers made so far: (type, (function name, its text)). *)
let print_funs : (Ast.l_type * (string * string)) list ref = ref []

(* [lit s]: the global holding the text [s] (made once per text). *)
let lit s =
  match List.assoc_opt s !literals with
  | Some g -> g
  | None ->
      let g = "@.lit." ^ string_of_int (List.length !literals) in
      literals := !literals @ [ (s, g) ];
      g

let string_of_literal (s, g) =
  let escaped = String.concat "\\0A" (String.split_on_char '\n' s) in
  g ^ " = private unnamed_addr constant [" ^ string_of_int (String.length s + 1)
  ^ " x i8] c\"" ^ escaped ^ "\\00\", align 1\n"

(* One line that prints the constant text [s]. Our texts have no %, so
   they can be printf's format directly. *)
let print_lit s = "  call i32 (ptr, ...) @printf(ptr " ^ lit s ^ ")\n"

let rec contains_list = function
  | Ast.TList _ -> true
  | Ast.TRecord fields -> List.exists (fun (_, t) -> contains_list t) fields
  | _ -> false

(* [print_fn t]: the name of the helper that prints a value of type [t]. *)
let rec print_fn t =
  match List.assoc_opt t !print_funs with
  | Some (name, _) -> name
  | None ->
      let ty = string_of_llvm_type (llvm_type_of t) in
      let body =
        match t with
        | Ast.TInt -> "  call i32 (ptr, ...) @printf(ptr " ^ lit "%d" ^ ", i32 %v)\n"
        | Ast.TBool ->
            "  %s = select i1 %v, ptr @.true, ptr @.false\n"
            ^ "  call i32 (ptr, ...) @printf(ptr %s)\n"
        | Ast.TArrow _ -> print_lit "<fun>"
        | Ast.TRecord fields ->
            (* {l1 = v1, l2 = v2}: each field is loaded and printed by its own helper *)
            let struct_t = string_of_struct (List.map (fun (_, ft) -> llvm_type_of ft) fields) in
            let field i (lab, ft) =
              let fty = string_of_llvm_type (llvm_type_of ft) in
              let n = string_of_int i in
              print_lit ((if i = 0 then "{" else ", ") ^ lab ^ " = ")
              ^ "  %a" ^ n ^ " = getelementptr " ^ struct_t ^ ", ptr %v, i32 0, i32 " ^ n ^ "\n"
              ^ "  %f" ^ n ^ " = load " ^ fty ^ ", ptr %a" ^ n ^ "\n"
              ^ "  call void @" ^ print_fn ft ^ "(" ^ fty ^ " %f" ^ n ^ ")\n"
            in
            String.concat "" (List.mapi field fields) ^ print_lit "}"
        | Ast.TList elem ->
            (* [] -> "[]";  otherwise "[" first (", " next)* "]" *)
            let ety = string_of_llvm_type (llvm_type_of elem) in
            let cell_t = string_of_struct (cons_cell elem) in
            let print_head p =     (* load the head of cell %p and print it *)
              "  %" ^ p ^ "h.a = getelementptr " ^ cell_t ^ ", ptr %" ^ p ^ ", i32 0, i32 0\n"
              ^ "  %" ^ p ^ "h = load " ^ ety ^ ", ptr %" ^ p ^ "h.a\n"
              ^ "  call void @" ^ print_fn elem ^ "(" ^ ety ^ " %" ^ p ^ "h)\n"
              ^ "  %" ^ p ^ "t.a = getelementptr " ^ cell_t ^ ", ptr %" ^ p ^ ", i32 0, i32 1\n"
              ^ "  %" ^ p ^ "t = load ptr, ptr %" ^ p ^ "t.a\n"
            in
            print_lit "["
            ^ "  %empty = icmp eq ptr %v, null\n"
            ^ "  br i1 %empty, label %done, label %first\n"
            ^ "first:\n" ^ print_head "v"
            ^ "  br label %loop\n"
            ^ "loop:\n"
            ^ "  %cur = phi ptr [ %vt, %first ], [ %curt, %more ]\n"
            ^ "  %end = icmp eq ptr %cur, null\n"
            ^ "  br i1 %end, label %done, label %more\n"
            ^ "more:\n" ^ print_lit ", " ^ print_head "cur"
            ^ "  br label %loop\n"
            ^ "done:\n" ^ print_lit "]"
      in
      let name = "print_" ^ string_of_int (List.length !print_funs) in
      let text =
        "define void @" ^ name ^ "(" ^ ty ^ " %v) {\nentry:\n" ^ body ^ "  ret void\n}\n"
      in
      print_funs := !print_funs @ [ (t, (name, text)) ];
      name

(* The printing code is chosen from the program's static type. *)
let epilogue ret t =
  (* [extra]: globals this printing needs (E4: the record's format string) *)
  let print_code, extra =
    match t with
    | Ast.TInt -> call_printf "@.str" ("i32 noundef "^unparse_result ret), ""
    | Ast.TBool ->
        let s = new_reg () in
        "  "^string_of_register s^" = select i1 "^unparse_result ret^", ptr @.true, ptr @.false\n"^
        call_printf "@.str.s" ("ptr noundef "^string_of_register s), ""
    | Ast.TArrow _ -> call_printf "@.str.s" "ptr noundef @.fun", ""
    | Ast.TRecord _ when not (contains_list t) ->
        (* E4: one printf, with a format string made for this record type *)
        let fmt, code, args = print_parts ret t in
        let final = new_reg () in
        String.concat "" code
        ^ "  "^string_of_register final^" = call i32 (ptr, ...) @printf(ptr noundef @.fmt"
        ^ String.concat "" (List.map (fun a -> ", " ^ a) args) ^ ")\n",
        "\n@.fmt = private unnamed_addr constant [" ^ string_of_int (String.length fmt + 2)
        ^ " x i8] c\"" ^ fmt ^ "\\0A\\00\", align 1\n"
    | Ast.TList _ | Ast.TRecord _ ->
        (* E5: call the helper for t, then print the newline; the helpers
           and their strings go after the declarations *)
        let f = print_fn t in
        let code =
          "  call void @" ^ f ^ "(" ^ string_of_llvm_type (llvm_type_of t) ^ " " ^ unparse_result ret ^ ")\n"
          ^ print_lit "\n" in
        (* only now are all the helpers and strings known (OCaml evaluates
           a pair right to left, so this must be a separate let) *)
        let extra =
          "\n" ^ String.concat "\n" (List.map (fun (_, (_, text)) -> text) !print_funs)
          ^ "\n" ^ String.concat "" (List.map string_of_literal !literals) in
        code, extra
  in
  print_code^
  "  ret i32 0\n"^
  "}\n\n"^
  "declare i32 @printf(ptr noundef, ...)\n"^
  "declare ptr @malloc(i64)\n"^
  "declare i32 @dprintf(i32, ptr, ...)\n"^
  "declare void @exit(i32)\n"^
  extra

let string_of_blocks blocks =
  List.fold_left (fun acc (l, b) ->
    acc^string_of_label l^":\n"^
    (List.fold_left (fun acc i -> acc^"  "^unparse_llvm_i i^"\n") "" b)
  ) "" blocks

(* A hoisted function: define <ret> @f_n(ptr %env, <param> %arg). *)
let string_of_fun (f : Closure_ir.fundef) =
  let blocks = compile_fun f in
  "define "^string_of_llvm_type (llvm_type_of f.ret)^" @"^fun_name f.id
  ^"(ptr %env, "^string_of_llvm_type (llvm_type_of (snd f.param))^" %arg) {\n"
  ^string_of_blocks blocks^"}\n\n"

(* The whole module: the hoisted functions, then @main. The counters are reset
   first, so compiling the same program twice gives the same text. *)
let string_of_program ast =
  count := 0;
  label_count := 0;
  literals := [];      (* E5 *)
  print_funs := [];
  let p = Closure_conv.convert_program ast in
  let funs_text = String.concat "" (List.map string_of_fun p.funs) in
  let ret, label, instrs, blocks = compile_program 0 [] p.main in
  preamble^funs_text^main_header^string_of_blocks (blocks@[(label, instrs)])
  ^epilogue ret (Ast_typed.type_of ast)
