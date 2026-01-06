open Types
open Utils

(* Provided functions - DO NOT MODIFY *)

(* Matches the next token in the list, throwing an error if it doesn't match the given token *)
let match_token (toks : token list) (tok : token) =
  match toks with
  | [] -> raise (InvalidInputException (string_of_token tok))
  | h :: t when h = tok -> t
  | h :: _ ->
      raise
        (InvalidInputException
           (Printf.sprintf "Expected %s from input %s, got %s"
              (string_of_token tok)
              (string_of_list string_of_token toks)
              (string_of_token h)))

(* Matches a sequence of tokens given as the second list in the order in which they appear, throwing an error if they don't match *)
let match_many (toks : token list) (to_match : token list) =
  List.fold_left match_token toks to_match

(* Return the next token in the token list as an option *)
let lookahead (toks : token list) =
  match toks with [] -> None | h :: t -> Some h

(* Return the token at the nth index in the token list as an option*)
let rec lookahead_many (toks : token list) (n : int) =
  match (toks, n) with
  | h :: _, 0 -> Some h
  | _ :: t, n when n > 0 -> lookahead_many t (n - 1)
  | _ -> None

(* Part 2: Parsing expressions *)

let rec parse_expr toks =
  match lookahead toks with
  | Some Tok_Let -> parse_let toks
  | Some Tok_If -> parse_if toks
  | Some Tok_Fun -> parse_fun toks
  | _ -> parse_or toks

and parse_let toks =
  let toks = match_token toks Tok_Let in
  let (is_rec, toks) =
    match lookahead toks with
    | Some Tok_Rec -> (true, match_token toks Tok_Rec)
    | _ -> (false, toks)
  in
  match lookahead toks with
  | Some (Tok_ID id) ->
      let toks = match_token toks (Tok_ID id) in
      let toks = match_token toks Tok_Equal in
      let (toks, e1) = parse_expr toks in
      let toks = match_token toks Tok_In in
      let (toks, e2) = parse_expr toks in
      (toks, Let (id, is_rec, e1, e2))
  | _ ->
      raise (InvalidInputException "expected identifier after let")

and parse_fun toks =
  let toks = match_token toks Tok_Fun in
  match lookahead toks with
  | Some (Tok_ID id) ->
      let toks = match_token toks (Tok_ID id) in
      let toks = match_token toks Tok_Arrow in
      let (toks, body) = parse_expr toks in
      (toks, Fun (id, body))
  | _ ->
      raise (InvalidInputException "bad function expression")

and parse_if toks =
  let toks = match_token toks Tok_If in
  let (toks, cond) = parse_expr toks in
  let toks = match_token toks Tok_Then in
  let (toks, t_branch) = parse_expr toks in
  let toks = match_token toks Tok_Else in
  let (toks, e_branch) = parse_expr toks in
  (toks, If (cond, t_branch, e_branch))

and parse_or toks =
  let (toks, left) = parse_and toks in
  match lookahead toks with
  | Some Tok_Or ->
      let toks = match_token toks Tok_Or in
      let (toks, right) = parse_or toks in
      (toks, Binop (Or, left, right))
  | _ ->
      (toks, left)

and parse_and toks =
  let (toks, left) = parse_equality toks in
  match lookahead toks with
  | Some Tok_And ->
      let toks = match_token toks Tok_And in
      let (toks, right) = parse_and toks in
      (toks, Binop (And, left, right))
  | _ ->
      (toks, left)

and parse_equality toks =
  let (toks, left) = parse_relational toks in
  match lookahead toks with
  | Some Tok_Equal ->
      let toks = match_token toks Tok_Equal in
      let (toks, right) = parse_equality toks in
      (toks, Binop (Equal, left, right))
  | Some Tok_NotEqual ->
      let toks = match_token toks Tok_NotEqual in
      let (toks, right) = parse_equality toks in
      (toks, Binop (NotEqual, left, right))
  | _ ->
      (toks, left)

and parse_relational toks =
  let (toks, left) = parse_additive toks in
  match lookahead toks with
  | Some Tok_Less ->
      let toks = match_token toks Tok_Less in
      let (toks, right) = parse_relational toks in
      (toks, Binop (Less, left, right))
  | Some Tok_Greater ->
      let toks = match_token toks Tok_Greater in
      let (toks, right) = parse_relational toks in
      (toks, Binop (Greater, left, right))
  | Some Tok_LessEqual ->
      let toks = match_token toks Tok_LessEqual in
      let (toks, right) = parse_relational toks in
      (toks, Binop (LessEqual, left, right))
  | Some Tok_GreaterEqual ->
      let toks = match_token toks Tok_GreaterEqual in
      let (toks, right) = parse_relational toks in
      (toks, Binop (GreaterEqual, left, right))
  | _ ->
      (toks, left)

and parse_additive toks =
  let (toks, left) = parse_multiplicative toks in
  match lookahead toks with
  | Some Tok_Add ->
      let toks = match_token toks Tok_Add in
      let (toks, right) = parse_additive toks in
      (toks, Binop (Add, left, right))
  | Some Tok_Sub ->
      let toks = match_token toks Tok_Sub in
      let (toks, right) = parse_additive toks in
      (toks, Binop (Sub, left, right))
  | _ ->
      (toks, left)

and parse_multiplicative toks =
  let (toks, left) = parse_concat toks in
  match lookahead toks with
  | Some Tok_Mult ->
      let toks = match_token toks Tok_Mult in
      let (toks, right) = parse_multiplicative toks in
      (toks, Binop (Mult, left, right))
  | Some Tok_Div ->
      let toks = match_token toks Tok_Div in
      let (toks, right) = parse_multiplicative toks in
      (toks, Binop (Div, left, right))
  | _ ->
      (toks, left)

and parse_concat toks =
  let (toks, left) = parse_unary toks in
  match lookahead toks with
  | Some Tok_Concat ->
      let toks = match_token toks Tok_Concat in
      let (toks, right) = parse_concat toks in
      (toks, Binop (Concat, left, right))
  | _ ->
      (toks, left)

and parse_unary toks =
  match lookahead toks with
  | Some Tok_Not ->
      let toks = match_token toks Tok_Not in
      let (toks, e) = parse_unary toks in
      (toks, Not e)
  | _ ->
      parse_app toks

and parse_app toks =
  let (toks, func) = parse_select toks in
  match lookahead toks with
  | Some (Tok_Int _)
  | Some (Tok_Bool _)
  | Some (Tok_String _)
  | Some (Tok_ID _)
  | Some Tok_LParen
  | Some Tok_LCurly ->
      let (toks, arg) = parse_primary toks in
      (toks, App (func, arg))
  | _ ->
      (toks, func)

and parse_select toks =
  let (toks, base) = parse_primary toks in
  match lookahead toks with
  | Some Tok_Dot ->
      let toks = match_token toks Tok_Dot in
      (match lookahead toks with
       | Some (Tok_ID id) ->
           let toks = match_token toks (Tok_ID id) in
           (toks, Select (Lab id, base))
       | _ ->
           raise (InvalidInputException "expected id after '.'"))
  | _ ->
      (toks, base)

and parse_primary toks =
  match lookahead toks with
  | Some (Tok_Int n) ->
      let toks = match_token toks (Tok_Int n) in
      (toks, Int n)
  | Some (Tok_Bool b) ->
      let toks = match_token toks (Tok_Bool b) in
      (toks, Bool b)
  | Some (Tok_String s) ->
      let toks = match_token toks (Tok_String s) in
      (toks, String s)
  | Some (Tok_ID id) ->
      let toks = match_token toks (Tok_ID id) in
      (toks, ID id)
  | Some Tok_LParen ->
      let toks = match_token toks Tok_LParen in
      let (toks, e) = parse_expr toks in
      let toks = match_token toks Tok_RParen in
      (toks, e)
  | Some Tok_LCurly ->
      parse_record toks
  | _ ->
      raise (InvalidInputException "bad primary expression")

and parse_record toks =
  let toks = match_token toks Tok_LCurly in
  match lookahead toks with
  | Some Tok_RCurly ->
      let toks = match_token toks Tok_RCurly in
      (toks, Record [])
  | _ ->
      let (toks, fields) = parse_record_body toks in
      let toks = match_token toks Tok_RCurly in
      (toks, Record fields)

and parse_record_body toks =
  match lookahead toks with
  | Some (Tok_ID id) ->
      let toks = match_token toks (Tok_ID id) in
      let toks = match_token toks Tok_Equal in
      let (toks, e) = parse_expr toks in
      (match lookahead toks with
       | Some Tok_Semi ->
           let toks = match_token toks Tok_Semi in
           let (toks, rest) = parse_record_body toks in
           (toks, (Lab id, e) :: rest)
       | _ ->
           (toks, [ (Lab id, e) ]))
  | _ ->
      raise (InvalidInputException "bad record body")

(* Part 3: Parsing mutop *)

let rec parse_mutop toks =
  match lookahead toks with
  (* NoOp: input is just ";;" *)
  | Some Tok_DoubleSemi ->
      let toks = match_token toks Tok_DoubleSemi in
      (toks, NoOp)

  (* Def: def x = expr ;;  — implicitly recursive top-level binding *)
  | Some Tok_Def ->
      let toks = match_token toks Tok_Def in
      (match lookahead toks with
       | Some (Tok_ID id) ->
           let toks = match_token toks (Tok_ID id) in
           let toks = match_token toks Tok_Equal in
           let (toks, e) = parse_expr toks in
           let toks = match_token toks Tok_DoubleSemi in
           (toks, Def (id, e))
       | _ ->
           raise (InvalidInputException "expected identifier after def"))

  (* Expr: expr ;; *)
  | _ ->
      let (toks, e) = parse_expr toks in
      let toks = match_token toks Tok_DoubleSemi in
      (toks, Expr e)

