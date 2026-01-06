open P4.Types
open P4.Lexer
open P4.Parser
open P4.Eval
open P4.Utils

module A = Alcotest

type run_test_mode = Parser | Eval


let assert_true b = A.check A.bool "assert_true" true b
let assert_false b = A.check A.bool "assert_false" false b
let assert_succeed () = assert_true true

let file_to_string file =
  let ch = open_in file in
  let s = really_input_string ch (in_channel_length ch) in
  close_in ch;
  s

let get_file fname = file_to_string ("data/" ^ fname)
let string_to_tokens s = tokenize s
let gen_ast_parse_expr file = get_file file |> tokenize |> parse_expr
let gen_ast_parse_mutop file = get_file file |> tokenize |> parse_mutop

let get_expr ast =
  let _, e = ast in
  e

let eval_expr_ast env ast =
  let e = ast |> get_expr in
  eval_expr env e

let eval_mutop_ast env ast =
  let e = ast |> get_expr in
  eval_mutop env e

let input_handler f =
  try
    let _ = f () in
    A.fail "Expected InvalidInputException, none received"
  with
  | InvalidInputException _ -> assert_succeed ()
  | ex ->
      A.fail ("Got " ^ Printexc.to_string ex ^ ", expected InvalidInputException")

let div_by_zero_ex_handler f =
  try
    let _ = f () in
    A.fail "Expected DivByZeroError, none received"
  with
  | DivByZeroError -> assert_succeed ()
  | ex ->
      A.fail ("Got " ^ Printexc.to_string ex ^ ", expected DivByZeroError")

let declare_error_ex_handler f =
  try
    let _ = f () in
    A.fail "Expected DeclareError, none received"
  with
  | DeclareError _ -> assert_succeed ()
  | ex ->
      A.fail ("Got " ^ Printexc.to_string ex ^ ", expected DeclareError")

let type_error_ex_handler f =
  try
    let _ = f () in
    A.fail "Expected TypeError, none received"
  with
  | TypeError _ -> assert_succeed ()
  | ex ->
      A.fail ("Got " ^ Printexc.to_string ex ^ ", expected TypeError")

let rec lookup env x =
  match env with
  | [] -> raise (DeclareError ("Unbound variable " ^ x))
  | (var, value) :: t -> if x = var then !value else lookup t x

let string_of_toks_expr (_, ast) = string_of_expr ast

let string_of_toks_mutop (_, ast) = string_of_mutop ast

let string_of_eval_mutop (env, expr) =
  let env_str = string_of_list (fun (x, e) -> x ^ (string_of_expr !e)) env in
  let expr_str = match expr with 
  | None -> "None" 
  | Some(e) -> string_of_expr e in
  env_str ^ " " ^ expr_str

let run_test_expr ~mode (input, our_parse, our_eval) _ =
  match mode with
  | Parser ->
      let student = input |> tokenize |> parse_expr in
      let exp = string_of_toks_expr our_parse in
      let stu = string_of_toks_expr student in
      if exp = stu then ()
      else A.fail ("parser error:\nexpected: " ^ exp ^ "\nstudent:  " ^ stu)
  | Eval ->
      let student = input |> tokenize |> parse_expr |> eval_expr_ast [] in
      let exp = string_of_expr our_eval in
      let stu = string_of_expr student in
      if exp = stu then ()
      else A.fail ("eval error:\nexpected: " ^ exp ^ "\nstudent:  " ^ stu)

let run_test_eval ~mode (input, our_parse, our_eval) _ =
  match mode with
  | Parser ->
      let student = input |> tokenize |> parse_mutop in
      let exp = string_of_toks_mutop our_parse in
      let stu = string_of_toks_mutop student in
      if exp = stu then ()
      else A.fail ("parser error:\nexpected: " ^ exp ^ "\nstudent:  " ^ stu)
  | Eval ->
      let student = input |> tokenize |> parse_mutop |> eval_mutop_ast [] in
      let exp = string_of_eval_mutop our_eval in
      let stu = string_of_eval_mutop student in
      if exp = stu then ()
      else A.fail ("eval error:\nexpected: " ^ exp ^ "\nstudent:  " ^ stu)
