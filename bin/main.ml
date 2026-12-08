(* bin/main.ml: command-line entry point for llang *)

open Llang.Parser_utils
open Llang.Interpreter
open Llang.Typing

(* ---------- Reading the program ---------- *)

let read_file file =
  In_channel.with_open_text file In_channel.input_all

let read_stdin () =
  In_channel.input_all stdin

(* ---------- Errors ---------- *)

(* Exception -> Message mapping *)
let message_of_exception = function
  | Failure msg -> msg
  | Division_by_zero -> "Runtime error: division by zero"
  | Sys_error msg -> "Error: " ^ msg
  | e -> "Unexpected error: " ^ Printexc.to_string e

let stage prefix f =
  try f () with
  | Failure msg -> failwith (prefix ^ ": " ^ msg)

(* ---------- Pipelines ---------- *)

let interpret src =
  let ast = parse_string src in
  let _typed = stage "Type error" (fun () -> type_synth ast) in (* Reject non well-typed expressions *)
  let v = stage "Runtime error" (fun () -> eval ast) in
  print_endline (string_of_value v)

let compile src =
  let ast = parse_string src in
  let typed = stage "Type error" (fun () -> type_synth ast) in
  print_string (Llang.Llvm_utils.string_of_program typed)

(* Type check only, and print the program's type (llang -t). *)
let type_check src =
  let ast = parse_string src in
  let typed = stage "Type error" (fun () -> type_synth ast) in
  print_endline (string_of_btype (Llang.Ast_typed.type_of typed))

let parse src =
  let ast = parse_string src in
  print_endline (unparse_ast ast)

(* Debug: print the program after closure conversion. *)
let closure_convert src =
  let ast = parse_string src in
  let typed = stage "Type error" (fun () -> type_synth ast) in
  print_string (Llang.Closure_ir.string_of_program (Llang.Closure_conv.convert_program typed))

(* ---------- REPL ---------- *)

let repl () =
  print_endline "Welcome to the L language REPL! (in OCaml)";
  print_endline "Insert an expression. Ctrl+D to exit.";
  let rec loop () =
    print_string "> "; flush stdout;
    match read_line () with
    | line ->
        (try interpret line with e -> prerr_endline (message_of_exception e));
        loop ()
    | exception End_of_file -> print_newline ()
  in
  loop ()

(* ---------- Command line ---------- *)

let usage () =
  prerr_endline "usage: llang -i [file] | llang -c [file] | llang -t [file] | llang -p [file] | llang --cc [file]";
  exit 2

let () =
  try
    match Array.to_list Sys.argv |> List.tl with
    | ["-i"; file] -> interpret (read_file file)
    | ["-i"]       -> repl ()
    | ["-c"; file] -> compile (read_file file)
    | ["-c"]       -> compile (read_stdin ())
    | ["-t"; file] -> type_check (read_file file)
    | ["-t"]       -> type_check (read_stdin ())
    | ["-p"; file] -> parse (read_file file)
    | ["-p"]       -> parse (read_stdin ())
    | ["--cc"; file] -> closure_convert (read_file file)
    | ["--cc"]       -> closure_convert (read_stdin ())
    | _            -> usage ()
  with e ->
    prerr_endline (message_of_exception e);
    exit 1