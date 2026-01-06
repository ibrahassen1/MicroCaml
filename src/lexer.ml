open Types

(* Part 1: Lexer — turns MicroCaml code into a token list *)

let tokenize (input : string) : token list =
  let s = input in
  let len = String.length s in

  (* whitespace to ignore *)
  let is_ws c = (c = ' ' || c = '\t' || c = '\n') in

  (* character classes *)
  let is_digit c = (c >= '0' && c <= '9') in
  let is_letter c =
    (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z')
  in
  let is_id_char c = is_letter c || is_digit c in

  (* skip spaces, tabs, newlines *)
  let rec skip_ws i =
    if i < len && is_ws s.[i] then skip_ws (i + 1) else i
  in

  (* scan a run of digits starting at j, return index after *)
  let rec scan_digits j =
    if j < len && is_digit s.[j] then scan_digits (j + 1) else j
  in

  (* read a positive int starting at i *)
  let read_int i =
    let j = scan_digits i in
    if j = i then
      raise (InvalidInputException "expected integer")
    else
      let n = int_of_string (String.sub s i (j - i)) in
      (n, j)
  in

  (* scan identifier/keyword chars starting at j *)
  let rec scan_id j =
    if j < len && is_id_char s.[j] then scan_id (j + 1) else j
  in

  (* read identifier or keyword starting at i *)
  let read_id_or_kw i =
    let j = scan_id i in
    let w = String.sub s i (j - i) in
    let tok =
      match w with
      | "true"  -> Tok_Bool true
      | "false" -> Tok_Bool false
      | "let"   -> Tok_Let
      | "rec"   -> Tok_Rec
      | "in"    -> Tok_In
      | "def"   -> Tok_Def
      | "if"    -> Tok_If
      | "then"  -> Tok_Then
      | "else"  -> Tok_Else
      | "fun"   -> Tok_Fun
      | "not"   -> Tok_Not
      | _       -> Tok_ID w
    in
    (tok, j)
  in

  (* scan forward in string literal until closing quote *)
  let rec scan_string j =
    if j >= len then
      raise (InvalidInputException "unterminated string")
    else if s.[j] = '"' then
      j
    else
      scan_string (j + 1)
  in

  (* read string starting at opening quote at i *)
  let read_string i =
    let j = scan_string (i + 1) in
    let contents = String.sub s (i + 1) (j - i - 1) in
    (Tok_String contents, j + 1)
  in

  (* try to lex a parenthesized negative integer: (-123) *)
  let try_paren_neg_int i =
    if i + 3 < len && s.[i] = '(' && s.[i + 1] = '-' && is_digit s.[i + 2]
    then
      let j = scan_digits (i + 2) in
      if j < len && s.[j] = ')' && j > i + 2 then
        let mag =
          int_of_string (String.sub s (i + 2) (j - i - 2))
        in
        Some (Tok_Int (-mag), j + 1)
      else
        None
    else
      None
  in

  (* main lexing loop *)
  let rec lex i acc =
    let i = skip_ws i in
    if i >= len then
      List.rev acc
    else
      match try_paren_neg_int i with
      | Some (tok, j) ->
          lex j (tok :: acc)
      | None ->
          if i + 1 < len then
            match s.[i], s.[i + 1] with
            | ';', ';' -> lex (i + 2) (Tok_DoubleSemi :: acc)
            | '-', '>' -> lex (i + 2) (Tok_Arrow :: acc)
            | '<', '=' -> lex (i + 2) (Tok_LessEqual :: acc)
            | '>', '=' -> lex (i + 2) (Tok_GreaterEqual :: acc)
            | '<', '>' -> lex (i + 2) (Tok_NotEqual :: acc)
            | '|', '|' -> lex (i + 2) (Tok_Or :: acc)
            | '&', '&' -> lex (i + 2) (Tok_And :: acc)
            | _        -> lex_single i acc
          else
            lex_single i acc

  (* fallback for single-character tokens + literals *)
  and lex_single i acc =
    match s.[i] with
    | '(' -> lex (i + 1) (Tok_LParen :: acc)
    | ')' -> lex (i + 1) (Tok_RParen :: acc)
    | '{' -> lex (i + 1) (Tok_LCurly :: acc)
    | '}' -> lex (i + 1) (Tok_RCurly :: acc)
    | '.' -> lex (i + 1) (Tok_Dot :: acc)
    | ';' -> lex (i + 1) (Tok_Semi :: acc)
    | '+' -> lex (i + 1) (Tok_Add :: acc)
    | '-' -> lex (i + 1) (Tok_Sub :: acc)
    | '*' -> lex (i + 1) (Tok_Mult :: acc)
    | '/' -> lex (i + 1) (Tok_Div :: acc)
    | '^' -> lex (i + 1) (Tok_Concat :: acc)
    | '=' -> lex (i + 1) (Tok_Equal :: acc)
    | '<' -> lex (i + 1) (Tok_Less :: acc)
    | '>' -> lex (i + 1) (Tok_Greater :: acc)
    | '"' ->
        let (tok, j) = read_string i in
        lex j (tok :: acc)
    | c when is_digit c ->
        let (n, j) = read_int i in
        lex j (Tok_Int n :: acc)
    | c when is_letter c ->
        let (tok, j) = read_id_or_kw i in
        lex j (tok :: acc)
    | '|' | '&' ->
        (* bare | or & is not valid in this language *)
        raise (InvalidInputException "invalid operator")
    | _ ->
        raise (InvalidInputException "bad character in input")
  in

  lex 0 []
