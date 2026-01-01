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
let rec eval_expr env = function
  | ID var_name -> lookup env var_name
  | Bool boolean_value -> Bool boolean_value
  | Int integer_value -> Int integer_value
  | String string_value -> String string_value
  | Not expr_to_negate -> (
      match eval_expr env expr_to_negate with
      | Bool b -> Bool (not b)
      | _ -> raise (TypeError "expected bool"))
  | Binop (operator, left_expr, right_expr) ->
      let left_val = eval_expr env left_expr in
      let right_val = eval_expr env right_expr in

      if operator = Add then
        match (left_val, right_val) with
        | Int num1, Int num2 -> Int (num1 + num2)
        | _ -> raise (TypeError "expected int")
      else if operator = Sub then
        match (left_val, right_val) with
        | Int num1, Int num2 -> Int (num1 - num2)
        | _ -> raise (TypeError "expected int")
      else if operator = Mult then
        match (left_val, right_val) with
        | Int num1, Int num2 -> Int (num1 * num2)
        | _ -> raise (TypeError "expected int")
      else if operator = Div then
        match (left_val, right_val) with
        | Int num1, Int num2 ->
            if num2 = 0 then raise DivByZeroError else Int (num1 / num2)
        | _ -> raise (TypeError "expected int")
      else if operator = Greater then
        match (left_val, right_val) with
        | Int num1, Int num2 -> Bool (num1 > num2)
        | _ -> raise (TypeError "expected int")
      else if operator = Less then
        match (left_val, right_val) with
        | Int num1, Int num2 -> Bool (num1 < num2)
        | _ -> raise (TypeError "expected int")
      else if operator = GreaterEqual then
        match (left_val, right_val) with
        | Int num1, Int num2 -> Bool (num1 >= num2)
        | _ -> raise (TypeError "expected int")
      else if operator = LessEqual then
        match (left_val, right_val) with
        | Int num1, Int num2 -> Bool (num1 <= num2)
        | _ -> raise (TypeError "expected int")
      else if operator = Concat then
        match (left_val, right_val) with
        | String string1, String string2 -> String (string1 ^ string2)
        | _ -> raise (TypeError "expected string")
      else if operator = Equal then
        match (left_val, right_val) with
        | Int num1, Int num2 -> Bool (num1 = num2)
        | Bool bool1, Bool bool2 -> Bool (bool1 = bool2)
        | String s1, String s2 -> Bool (s1 = s2)
        | _ -> raise (TypeError "can't compare")
      else if operator = NotEqual then
        match (left_val, right_val) with
        | Int num1, Int num2 -> Bool (num1 <> num2)
        | Bool bool1, Bool bool2 -> Bool (bool1 <> bool2)
        | String string1, String string2 -> Bool (string1 <> string2)
        | _ -> raise (TypeError "cant compare")
      else if operator = Or then
        match (left_val, right_val) with
        | Bool bool1, Bool bool2 -> Bool (bool1 || bool2)
        | _ -> raise (TypeError "expected bool")
      else if operator = And then
        match (left_val, right_val) with
        | Bool bool1, Bool bool2 -> Bool (bool1 && bool2)
        | _ -> raise (TypeError "expected bool")
      else raise (TypeError "invalid operator")
  | If (condition, then_expr, else_expr) -> (
      match eval_expr env condition with
      | Bool true -> eval_expr env then_expr
      | Bool false -> eval_expr env else_expr
      | _ -> raise (TypeError "expected bool"))
  | Let (var_name, is_recursive, bound_expr, body_expr) ->
      if is_recursive then (
        let env1 = extend_tmp env var_name in
        let bound_value = eval_expr env1 bound_expr in
        update env1 var_name bound_value;
        eval_expr env1 body_expr)
      else
        let bound_value = eval_expr env bound_expr in
        let env1 = extend env var_name bound_value in
        eval_expr env1 body_expr
  | Fun (param, body) -> Closure (env, param, body)
  | App (func_expr, arg_expr) -> (
      match eval_expr env func_expr with
      | Closure (closure_env, param, body) ->
          let arg_value = eval_expr env arg_expr in
          let env1 = extend closure_env param arg_value in
          eval_expr env1 body
      | _ -> raise (TypeError "not a function"))
  | Record field_exprs ->
      let eval_field (label, expr) = (label, eval_expr env expr) in
      Record (List.map eval_field field_exprs)
  | Select (Lab field_name, record_expr) -> (
      match eval_expr env record_expr with
      | Record fields ->
          let rec find_field = function
            | [] -> raise (SelectError "field not found")
            | (Lab name, value) :: remaining_fields ->
                if field_name = name then value else find_field remaining_fields
          in
          find_field fields
      | _ -> raise (TypeError "not record"))

(* Part 2: Evaluating mutop directive *)
let eval_mutop env m =
  match m with
  | Def (var, expr) ->
      let env1 = extend_tmp env var in
      let result = eval_expr env1 expr in
      let _ = update env1 var result in
      (env1, Some result)
  | Expr expr ->
      let eval = eval_expr env expr in
      (env, Some eval)
  | NoOp -> (env, None)
  | _ -> raise (TypeError "invalid input")
