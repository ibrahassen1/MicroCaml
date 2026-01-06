open Types

(* Provided functions - DO NOT MODIFY *)

(* Adds mapping [x:v] to environment [env] *)
let extend env x v = (x, ref v) :: env

(* Returns [v] if [x:v] is a mapping in [env]; uses the
   most recent if multiple mappings for [x] are present *)
let rec lookup env x =
  match env with
  | [] -> raise (DeclareError ("Unbound variable " ^ x))
  | (var, value) :: t -> if x = var then !value else lookup t x

(* Creates a placeholder mapping for [x] in [env]; needed
   for handling recursive definitions *)
let extend_tmp env x = (x, ref (Int 0)) :: env

(* Updates the (most recent) mapping in [env] for [x] to [v] *)
let rec update env x v =
  match env with
  | [] -> raise (DeclareError ("Unbound variable " ^ x))
  | (var, value) :: t -> if x = var then value := v else update t x v

(* Part 1: Evaluating expressions *)

(* Evaluates MicroCaml expression [e] in environment [env],
   returning an expression, or throwing an exception on error *)
let rec eval_expr env e =
  match e with
  (* literals evaluate to themselves *)
  | Int _ | Bool _ | String _ -> e

  (* identifier lookup *)
  | ID x ->
      lookup env x

  (* closures already carry their environment *)
  | Closure _ ->
      e

  (* anonymous function: close over the current environment *)
  | Fun (x, body) ->
      Closure (env, x, body)

  (* unary not *)
  | Not e1 ->
      let v = eval_expr env e1 in
      (match v with
       | Bool b -> Bool (not b)
       | _ -> raise (TypeError "Expected type bool for not"))

  (* binary operators *)
  | Binop (op, e1, e2) ->
      let v1 = eval_expr env e1 in
      let v2 = eval_expr env e2 in

      let eq_values v1 v2 =
        match v1, v2 with
        | Int a, Int b -> a = b
        | Bool a, Bool b -> a = b
        | String a, String b -> a = b
        (* comparing closures is not allowed *)
        | Closure _, _
        | _, Closure _ ->
            raise (TypeError "Cannot compare functions for equality")
        (* everything else is a type error for equality in this project *)
        | _ ->
            raise (TypeError "Type mismatch in equality")
      in

      (match op, v1, v2 with
       (* arithmetic: ints only *)
       | Add, Int a, Int b -> Int (a + b)
       | Sub, Int a, Int b -> Int (a - b)
       | Mult, Int a, Int b -> Int (a * b)
       | Div, Int _, Int 0 -> raise DivByZeroError
       | Div, Int a, Int b -> Int (a / b)

       (* concatenation: strings only *)
       | Concat, String a, String b -> String (a ^ b)

       (* relational: ints only *)
       | Less, Int a, Int b -> Bool (a < b)
       | Greater, Int a, Int b -> Bool (a > b)
       | LessEqual, Int a, Int b -> Bool (a <= b)
       | GreaterEqual, Int a, Int b -> Bool (a >= b)

       (* boolean: bools only *)
       | And, Bool a, Bool b -> Bool (a && b)
       | Or,  Bool a, Bool b -> Bool (a || b)

       (* equality / inequality *)
       | Equal, v1, v2 -> Bool (eq_values v1 v2)
       | NotEqual, v1, v2 -> Bool (not (eq_values v1 v2))

       (* any other type combo is an error *)
       | (Add | Sub | Mult | Div), _, _
       | (Less | Greater | LessEqual | GreaterEqual), _, _
       | (And | Or), _, _
       | Concat, _, _
       | (Equal | NotEqual), _, _ ->
           raise (TypeError "Type mismatch in binary operation"))

  (* conditionals *)
  | If (cond, t_branch, e_branch) ->
      let vc = eval_expr env cond in
      (match vc with
       | Bool true -> eval_expr env t_branch
       | Bool false -> eval_expr env e_branch
       | _ -> raise (TypeError "Expected type bool in if guard"))

  (* let / let rec *)
  | Let (x, is_rec, e1, e2) ->
      if is_rec then
        (* recursive: insert tmp binding first, then update *)
        let env' = extend_tmp env x in
        let v1 = eval_expr env' e1 in
        update env' x v1;
        eval_expr env' e2
      else
        let v1 = eval_expr env e1 in
        let env' = extend env x v1 in
        eval_expr env' e2

  (* application *)
  | App (e1, e2) ->
      let vf = eval_expr env e1 in
      let va = eval_expr env e2 in
      (match vf with
       | Closure (cenv, x, body) ->
           let env' = extend cenv x va in
           eval_expr env' body
       | _ ->
           raise (TypeError "Not a function"))

  (* records: evaluate fields *)
  | Record fields ->
      let eval_field (lab, ex) = (lab, eval_expr env ex) in
      Record (List.map eval_field fields)

  (* selection: expression must be a record *)
  | Select (lab, ex) ->
      let v = eval_expr env ex in
      (match v with
       | Record fields ->
           let rec find = function
             | [] -> raise (SelectError "Label not found")
             | (l, v') :: t -> if l = lab then v' else find t
           in
           find fields
       | _ ->
           raise (TypeError "Not a record"))

(* Part 2: Evaluating mutop directive *)

(* Evaluates MicroCaml mutop directive [m] in environment [env],
   returning a possibly updated environment paired with
   a value option; throws an exception on error *)
let eval_mutop env m =
  match m with
  | NoOp ->
      (env, None)
  | Expr e ->
      let v = eval_expr env e in
      (env, Some v)
  | Def (x, e) ->
      (* def is implicitly recursive *)
      let env' = extend_tmp env x in
      let v = eval_expr env' e in
      update env' x v;
      (env', Some v)