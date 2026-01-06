open TestUtils
open P4.Lexer
open P4.Parser
open P4.Types

let mutop_parser_result = A.testable pp_mutop_parser_result (=)
let expr_parser_result = A.testable pp_expr_parser_result (=)
let expr_eval_result = A.testable pp_expr_eval_result (=)
let mutop_eval_result = A.testable pp_mutop_eval_result (=)
let option_eval_result = A.testable pp_option_eval_result (=)

(* sanity check *)
let test_nothing = (
  ";;",
  ([], NoOp),
  ([], None)
)

(* simple expression tests *)
let test_expr_add1 = (
  "let add1 = fun x -> x + 1 in add1 1",
  ([], Let ("add1", false, Fun ("x", Binop (Add, ID "x", (Int 1))), 
    App (ID "add1", (Int 1)))),
  Int 2
)

let test_expr_apply = (
  "let apply = fun x -> fun y -> x y in let add1 = fun z -> z + 1 in (apply add1) 5",
  ([], Let ("apply", false, Fun ("x", Fun ("y", App (ID "x", ID "y"))), 
    Let ("add1", false, Fun ("z", Binop (Add, ID "z", (Int 1))), 
      App (App (ID "apply", ID "add1"), (Int 5))))),
   Int 6
)

let test_expr_double_fun = (
  "((fun x -> fun y -> x + y) 5) 2" ,
  ([], App (App (Fun ("x", Fun ("y", Binop (Add, ID "x", ID "y"))), (Int 5)), (Int 2))),
  Int 7
)

let test_expr_let_if =  (
  "let sanity = if 1 = 1 then true else false in sanity",
  ([], Let ("sanity", false, 
    If (Binop (Equal, (Int 1), (Int 1)), (Bool true), 
      (Bool false)), 
    ID "sanity")),
  Bool true
)

let test_expr_let_fun = (
  "let abc = fun a -> a + 1 in abc 1",
  ([], Let ("abc", false, Fun ("a", Binop (Add, ID "a", (Int 1))), 
    App (ID "abc", (Int 1)))),
  Int 2
)

let test_expr_minus_one = (
  "let x = 1-1 in x",
  ([], Let ("x", false, Binop (Sub, (Int 1), (Int 1)), ID "x")),
  Int 0
)

let test_expr_nested_let =  (
  "let a = 1 in let b = 2 in let c = 3 in let d = 4 in let e = 5 in let f = 6 in let g = 7 in let h = 8 in let i = 9 in let j = 10 in a+b+c+d+e+f+g+h",
  ([], Let ("a", false, (Int 1),
   Let ("b", false, (Int 2), Let ("c", false, (Int 3),
     Let ("d", false, (Int 4),
      Let ("e", false, (Int 5),
       Let ("f", false, (Int 6),
        Let ("g", false, (Int 7),
         Let ("h", false, (Int 8),
          Let ("i", false, (Int 9),
           Let ("j", false, (Int 10),
            Binop (Add, ID "a",
             Binop (Add, ID "b",
              Binop (Add, ID "c",
               Binop (Add, ID "d",
                Binop (Add, ID "e",
                 Binop (Add, ID "f", Binop (Add, ID "g", ID "h")))))))))))))))))),
  Int 36
)
  
let test_expr_simple_equal = (
  "1 = 1",
  ([], Binop (Equal, (Int 1), (Int 1))),
  Bool true
)

let test_expr_simple_concat =  (
  "\"Hello\" ^ \" World!\"",
  ([], Binop (Concat, (String "Hello"), (String " World!"))),
  String "Hello World!"
)

let test_expr_simple_div =  (
  "15 / 3",
  ([], Binop (Div, (Int 15), (Int 3))) ,
  Int 5
 )
 
let test_expr_simple_mult = (
  "5 * 3",
  ([], Binop (Mult, (Int 5), (Int 3))),
  Int 15
)

let test_expr_simple_sub = (
  "3 - 2",
  ([], Binop (Sub, (Int 3), (Int 2))),
  Int 1
)

let test_expr_simple_sum = (
  "1 + 2",
  ([], Binop (Add, (Int 1), (Int 2))),
  Int 3
)
  
let test_expr_single_and = (
  "true && true",
  ([], Binop (And, (Bool true), (Bool true))),
  Bool true
 )
 
let test_expr_single_bool = (
  "false",
  ([], (Bool false)),
  Bool false
 )
 
let test_expr_single_fun = (
  "(fun x -> x + 1) 1",
  ([], App (Fun ("x", Binop (Add, ID "x", (Int 1))), (Int 1))),
  Int 2
)

let test_expr_single_if = (
  "if 1 = 2 then false else true",
  ([], If (Binop (Equal, (Int 1), (Int 2)), (Bool false), (Bool true))),
  Bool true
)

let test_expr_single_let = (
  "let x = 42 in x",
  ([], Let ("x", false, (Int 42), ID "x")),
  Int 42
)

let test_expr_single_notequal = (
  "1 <> 2",
  ([], Binop (NotEqual, (Int 1), (Int 2))),
  Bool true
)

let test_expr_single_not = (
  "not true",
  ([], Not ((Bool true))),
  Bool false
)

let test_expr_single_number = (
  "42",
  ([], (Int 42)),
  Int 42
 )
 
let test_expr_single_or = (
  "true || false",
  ([], Binop (Or, (Bool true), (Bool false))),
  Bool true
 )
 
let test_expr_single_string = (
  "\"Hello World!\"",
  ([], (String "Hello World!")),
  String "Hello World!"
)

let test_expr_shadow =  (
  "let x = 20 in let f = fun x -> x + 22 in f x",
  ([], Let ("x", false, (Int 20), Let ("f", false, Fun ("x", Binop (Add, ID "x", (Int 22))), App (ID "f", ID "x")))),
  Int 42
)

(* record expression tests *)
let test_expr_record_empty = (
  "{}",
  ([], Record []),
  Record []
)

let test_expr_record1 = (
  "{length=18}",
  ([], Record [ (Lab "length", Int 18) ]),
  Record [ (Lab "length", Int 18) ]
)

let test_expr_record2 = (
  "{length=7; height=255}",
  ([], Record [ (Lab "length", Int 7); (Lab "height", Int 255) ]),
  Record [ (Lab "length", Int 7); (Lab "height", Int 255) ]
)

let test_expr_record3 = (
  "{length=7; height=255; color=\"Red\"}",
  ([], Record [ (Lab "length", Int 7); (Lab "height", Int 255); (Lab "color", String "Red"); ] ),
  Record [ (Lab "length", Int 7); (Lab "height", Int 255); (Lab "color", String "Red"); ]
)
let test_expr_record_select = (
  "{length=7; height=255}.length",
  ([], Select (Lab "length", Record [ (Lab "length", Int 7); (Lab "height", Int 255) ])),
  Int 7 
)

let test_expr_record_select_let = (
  "let x = {length=7; height=255; color=\"Red\"} in x.color",
  ([], Let ( "x", false, Record [
    (Lab "length", Int 7);
    (Lab "height", Int 255);
    (Lab "color", String "Red"); ],
  Select (Lab "color", ID "x"))),
  String "Red" 
)

(* error / misc tests *)
let public_err_div_by_zero _ =
  let ast = ([], Let ("x", false, Binop (Div, (Int 1), (Int 0)), ID "x")) in
  div_by_zero_ex_handler (fun () -> eval_expr_ast [] ast)

let public_err_def_not_top_level _ = 
  input_handler (fun () -> "let x = 5 in let y = 3 in def z = 33;;" |> tokenize |> parse_mutop) 

let () =
  let open A in
  run
    "Public"
    [
      "public",
      [
  (* Parser tests *)
  test_case "public_parser_nothing" `Quick (run_test_eval ~mode:Parser test_nothing);
  test_case "public_parser_expr_add1" `Quick (run_test_expr ~mode:Parser test_expr_add1);
  test_case "public_parser_expr_apply" `Quick (run_test_expr ~mode:Parser test_expr_apply);
  test_case "public_parser_expr_double_fun" `Quick (run_test_expr ~mode:Parser test_expr_double_fun);
  test_case "public_parser_expr_let_if" `Quick (run_test_expr ~mode:Parser test_expr_let_if);
  test_case "public_parser_expr_let_fun" `Quick (run_test_expr ~mode:Parser test_expr_let_fun);
  test_case "public_parser_expr_minus_one" `Quick (run_test_expr ~mode:Parser test_expr_minus_one);
  test_case "public_parser_expr_nested_let" `Quick (run_test_expr ~mode:Parser test_expr_nested_let);
  test_case "public_parser_expr_simple_equal" `Quick (run_test_expr ~mode:Parser test_expr_simple_equal);
  test_case "public_parser_expr_simple_concat" `Quick (run_test_expr ~mode:Parser test_expr_simple_concat);
  test_case "public_parser_expr_simple_div" `Quick (run_test_expr ~mode:Parser test_expr_simple_div);
  test_case "public_parser_expr_simple_mult" `Quick (run_test_expr ~mode:Parser test_expr_simple_mult);
  test_case "public_parser_expr_simple_sub" `Quick (run_test_expr ~mode:Parser test_expr_simple_sub);
  test_case "public_parser_expr_simple_sum" `Quick (run_test_expr ~mode:Parser test_expr_simple_sum);
  test_case "public_parser_expr_single_and" `Quick (run_test_expr ~mode:Parser test_expr_single_and);
  test_case "public_parser_expr_single_bool" `Quick (run_test_expr ~mode:Parser test_expr_single_bool);
  test_case "public_parser_expr_single_fun" `Quick (run_test_expr ~mode:Parser test_expr_single_fun);
  test_case "public_parser_expr_single_if" `Quick (run_test_expr ~mode:Parser test_expr_single_if);
  test_case "public_parser_expr_single_let" `Quick (run_test_expr ~mode:Parser test_expr_single_let);
  test_case "public_parser_expr_single_notequal" `Quick (run_test_expr ~mode:Parser test_expr_single_notequal);
  test_case "public_parser_expr_single_not" `Quick (run_test_expr ~mode:Parser test_expr_single_not);
  test_case "public_parser_expr_single_number" `Quick (run_test_expr ~mode:Parser test_expr_single_number);
  test_case "public_parser_expr_single_or" `Quick (run_test_expr ~mode:Parser test_expr_single_or);
  test_case "public_parser_expr_single_string" `Quick (run_test_expr ~mode:Parser test_expr_single_string);
  test_case "public_parser_expr_shadow" `Quick (run_test_expr ~mode:Parser test_expr_shadow);
  test_case "public_parser_expr_record_empty" `Quick (run_test_expr ~mode:Parser test_expr_record_empty);
  test_case "public_parser_expr_record1" `Quick (run_test_expr ~mode:Parser test_expr_record1);
  test_case "public_parser_expr_record2" `Quick (run_test_expr ~mode:Parser test_expr_record2);
  test_case "public_parser_expr_record3" `Quick (run_test_expr ~mode:Parser test_expr_record3);
  test_case "public_parser_expr_record_select" `Quick (run_test_expr ~mode:Parser test_expr_record_select);
  test_case "public_parser_expr_record_select_let" `Quick (run_test_expr ~mode:Parser test_expr_record_select_let);
  (* Error/misc tests *)
  test_case "public_err_div_by_zero" `Quick public_err_div_by_zero;
  test_case "public_err_def_not_top_level" `Quick public_err_def_not_top_level;
      ];
    ]
