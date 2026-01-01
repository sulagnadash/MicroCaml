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
let token_to_op = function
  | Tok_Add -> Add
  | Tok_Sub -> Sub
  | Tok_Mult -> Mult
  | Tok_Div -> Div
  | Tok_Concat -> Concat
  | Tok_Greater -> Greater
  | Tok_Less -> Less
  | Tok_GreaterEqual -> GreaterEqual
  | Tok_LessEqual -> LessEqual
  | Tok_Equal -> Equal
  | Tok_NotEqual -> NotEqual
  | Tok_Or -> Or
  | Tok_And -> And
  | _ -> raise (InvalidInputException "operator invalid")

let rec parse_expr toks =
  match lookahead toks with
  | Some Tok_Let -> parse_let toks
  | Some Tok_If -> parse_if toks
  | Some Tok_Fun -> parse_fun toks
  | _ -> parse_or toks

and parse_let toks =
  let toks = match_token toks Tok_Let in
  let is_rec, toks =
    match lookahead toks with
    | Some Tok_Rec -> (true, match_token toks Tok_Rec)
    | _ -> (false, toks)
  in
  let id =
    match lookahead toks with
    | Some (Tok_ID x) ->
        let toks = match_token toks (Tok_ID x) in
        (x, toks)
    | _ -> raise (InvalidInputException "error")
  in
  let toks = match_token (snd id) Tok_Equal in
  let toks, expr1 = parse_expr toks in
  let toks = match_token toks Tok_In in
  let toks, expr2 = parse_expr toks in
  (toks, Let (fst id, is_rec, expr1, expr2))

and parse_if toks =
  let toks = match_token toks Tok_If in
  let toks, cond = parse_expr toks in
  let toks = match_token toks Tok_Then in
  let toks, then_expr = parse_expr toks in
  let toks = match_token toks Tok_Else in
  let toks, else_expr = parse_expr toks in
  (toks, If (cond, then_expr, else_expr))

and parse_fun toks =
  let toks = match_token toks Tok_Fun in
  let param =
    match lookahead toks with
    | Some (Tok_ID x) ->
        let toks = match_token toks (Tok_ID x) in
        (x, toks)
    | _ -> raise (InvalidInputException "error")
  in
  let toks = match_token (snd param) Tok_Arrow in
  let toks, body = parse_expr toks in
  (toks, Fun (fst param, body))

and parse_or toks =
  let toks, left = parse_and toks in
  match lookahead toks with
  | Some Tok_Or ->
      let toks = match_token toks Tok_Or in
      let toks, right = parse_or toks in
      (toks, Binop (Or, left, right))
  | _ -> (toks, left)

and parse_and toks =
  let toks, left = parse_equality toks in
  match lookahead toks with
  | Some Tok_And ->
      let toks = match_token toks Tok_And in
      let toks, right = parse_and toks in
      (toks, Binop (And, left, right))
  | _ -> (toks, left)

and parse_equality toks =
  let toks, left = parse_relational toks in
  match lookahead toks with
  | Some Tok_Equal ->
      let toks = match_token toks Tok_Equal in
      let toks, right = parse_equality toks in
      (toks, Binop (Equal, left, right))
  | Some Tok_NotEqual ->
      let toks = match_token toks Tok_NotEqual in
      let toks, right = parse_equality toks in
      (toks, Binop (NotEqual, left, right))
  | _ -> (toks, left)

and parse_relational toks =
  let toks, left = parse_additive toks in
  match lookahead toks with
  | Some Tok_Less ->
      let toks = match_token toks Tok_Less in
      let toks, right = parse_relational toks in
      (toks, Binop (Less, left, right))
  | Some Tok_Greater ->
      let toks = match_token toks Tok_Greater in
      let toks, right = parse_relational toks in
      (toks, Binop (Greater, left, right))
  | Some Tok_LessEqual ->
      let toks = match_token toks Tok_LessEqual in
      let toks, right = parse_relational toks in
      (toks, Binop (LessEqual, left, right))
  | Some Tok_GreaterEqual ->
      let toks = match_token toks Tok_GreaterEqual in
      let toks, right = parse_relational toks in
      (toks, Binop (GreaterEqual, left, right))
  | _ -> (toks, left)

and parse_additive toks =
  let toks, left = parse_multiplicative toks in
  match lookahead toks with
  | Some Tok_Add ->
      let toks = match_token toks Tok_Add in
      let toks, right = parse_additive toks in
      (toks, Binop (Add, left, right))
  | Some Tok_Sub ->
      let toks = match_token toks Tok_Sub in
      let toks, right = parse_additive toks in
      (toks, Binop (Sub, left, right))
  | _ -> (toks, left)

and parse_multiplicative toks =
  let toks, left = parse_concat toks in
  match lookahead toks with
  | Some Tok_Mult ->
      let toks = match_token toks Tok_Mult in
      let toks, right = parse_multiplicative toks in
      (toks, Binop (Mult, left, right))
  | Some Tok_Div ->
      let toks = match_token toks Tok_Div in
      let toks, right = parse_multiplicative toks in
      (toks, Binop (Div, left, right))
  | _ -> (toks, left)

and parse_concat toks =
  let toks, left = parse_unary toks in
  match lookahead toks with
  | Some Tok_Concat ->
      let toks = match_token toks Tok_Concat in
      let toks, right = parse_concat toks in
      (toks, Binop (Concat, left, right))
  | _ -> (toks, left)

and parse_unary toks =
  match lookahead toks with
  | Some Tok_Not ->
      let toks = match_token toks Tok_Not in
      let toks, expr = parse_unary toks in
      (toks, Not expr)
  | _ -> parse_app toks

and parse_app toks =
  let toks, func = parse_select toks in
  match lookahead toks with
  | Some
      ( Tok_Int _ | Tok_Bool _ | Tok_String _ | Tok_ID _ | Tok_LParen
      | Tok_LCurly ) ->
      let toks, arg = parse_primary toks in
      (toks, App (func, arg))
  | _ -> (toks, func)

and parse_select toks =
  let toks, expr = parse_primary toks in
  match lookahead toks with
  | Some Tok_Dot ->
      let toks = match_token toks Tok_Dot in
      let c =
        match lookahead toks with
        | Some (Tok_ID x) ->
            let toks = match_token toks (Tok_ID x) in
            (Lab x, toks)
        | _ -> raise (InvalidInputException "errorr")
      in
      (snd c, Select (fst c, expr))
  | _ -> (toks, expr)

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
  | Some (Tok_ID x) ->
      let toks = match_token toks (Tok_ID x) in
      (toks, ID x)
  | Some Tok_LParen ->
      let toks = match_token toks Tok_LParen in
      let toks, expr = parse_expr toks in
      let toks = match_token toks Tok_RParen in
      (toks, expr)
  | Some Tok_LCurly ->
      let toks = match_token toks Tok_LCurly in
      let toks, fields = parse_record_body toks in
      let toks = match_token toks Tok_RCurly in
      (toks, Record fields)
  | _ -> raise (InvalidInputException "error")

and parse_record_body toks =
  let rec parse_fields toks acc =
    match lookahead toks with
    | Some (Tok_ID x) -> (
        let toks = match_token toks (Tok_ID x) in
        let toks = match_token toks Tok_Equal in
        let toks, expr = parse_expr toks in
        match lookahead toks with
        | Some Tok_Semi ->
            let toks = match_token toks Tok_Semi in
            parse_fields toks ((Lab x, expr) :: acc)
        | _ -> (toks, List.rev ((Lab x, expr) :: acc)))
    | _ -> (toks, List.rev acc)
  in
  parse_fields toks []

(* Part 3: Parsing mutop *)

let rec parse_mutop toks =
  match lookahead toks with
  | Some Tok_Def -> parse_def_mutop toks
  | Some Tok_DoubleSemi ->
      let toks = match_token toks Tok_DoubleSemi in
      (toks, NoOp)
  | _ -> parse_expr_mutop toks

and parse_def_mutop toks =
  let toks = match_token toks Tok_Def in
  let id =
    match lookahead toks with
    | Some (Tok_ID x) -> (x, match_token toks (Tok_ID x))
    | _ -> raise (InvalidInputException "error")
  in
  let toks = match_token (snd id) Tok_Equal in
  let toks, expr = parse_expr toks in
  let toks = match_token toks Tok_DoubleSemi in
  (toks, Def (fst id, expr))

and parse_expr_mutop toks =
  let toks, expr = parse_expr toks in
  let toks = match_token toks Tok_DoubleSemi in
  (toks, Expr expr)
