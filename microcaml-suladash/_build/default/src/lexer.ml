open Types

(* Scanner *)
let re_arrow = Str.regexp "->"
let re_dbsemi = Str.regexp ";;"
let re_noteq = Str.regexp "<>"
let re_greq = Str.regexp ">="
let re_leq = Str.regexp "<="
let re_or = Str.regexp "||"
let re_and = Str.regexp "&&"
let re_lparen = Str.regexp "("
let re_rparen = Str.regexp ")"
let re_lcurl = Str.regexp "{"
let re_rcurl = Str.regexp "}"
let re_dot = Str.regexp "\\."
let re_eq = Str.regexp "="
let re_gre = Str.regexp ">"
let re_less = Str.regexp "<"
let re_sub = Str.regexp "-"
let re_add = Str.regexp "\\+"
let re_mult = Str.regexp "\\*"
let re_div = Str.regexp "/"
let re_cat = Str.regexp "\\^"
let re_semi = Str.regexp ";"
let re_true = Str.regexp "true"
let re_false = Str.regexp "false"
let re_if = Str.regexp "if"
let re_then = Str.regexp "then"
let re_else = Str.regexp "else"
let re_let = Str.regexp "let"
let re_rec = Str.regexp "rec"
let re_in = Str.regexp "in"
let re_def = Str.regexp "def"
let re_fun = Str.regexp "fun"
let re_not = Str.regexp "not"
let re_posint = Str.regexp "[0-9]+"
let re_negint = Str.regexp "-\\([0-9]+\\)"
let re_str = Str.regexp "\"\\([^\"]*\\)\""
let re_id = Str.regexp "[a-zA-Z][a-zA-Z0-9]*"
let re_space = Str.regexp "[ \t\n]+"

let tokenize str =
  let rec tok pos s =
    if pos >= String.length s then [] (* Skip whitespace *)
    else if Str.string_match re_space s pos then
      let len = String.length (Str.matched_string s) in
      tok (pos + len) s (* Multi-character tokens *)
    else if Str.string_match re_arrow s pos then Tok_Arrow :: tok (pos + 2) s
    else if Str.string_match re_dbsemi s pos then
      Tok_DoubleSemi :: tok (pos + 2) s
    else if Str.string_match re_noteq s pos then Tok_NotEqual :: tok (pos + 2) s
    else if Str.string_match re_greq s pos then
      Tok_GreaterEqual :: tok (pos + 2) s
    else if Str.string_match re_leq s pos then Tok_LessEqual :: tok (pos + 2) s
    else if Str.string_match re_or s pos then Tok_Or :: tok (pos + 2) s
    else if Str.string_match re_and s pos then Tok_And :: tok (pos + 2) s
      (* Single-character tokens *)
    else if Str.string_match re_lparen s pos then Tok_LParen :: tok (pos + 1) s
    else if Str.string_match re_rparen s pos then Tok_RParen :: tok (pos + 1) s
    else if Str.string_match re_lcurl s pos then Tok_LCurly :: tok (pos + 1) s
    else if Str.string_match re_rcurl s pos then Tok_RCurly :: tok (pos + 1) s
    else if Str.string_match re_dot s pos then Tok_Dot :: tok (pos + 1) s
    else if Str.string_match re_eq s pos then Tok_Equal :: tok (pos + 1) s
    else if Str.string_match re_gre s pos then Tok_Greater :: tok (pos + 1) s
    else if Str.string_match re_less s pos then Tok_Less :: tok (pos + 1) s
    else if Str.string_match re_add s pos then Tok_Add :: tok (pos + 1) s
    else if Str.string_match re_sub s pos then Tok_Sub :: tok (pos + 1) s
    else if Str.string_match re_mult s pos then Tok_Mult :: tok (pos + 1) s
    else if Str.string_match re_div s pos then Tok_Div :: tok (pos + 1) s
    else if Str.string_match re_cat s pos then Tok_Concat :: tok (pos + 1) s
    else if Str.string_match re_semi s pos then Tok_Semi :: tok (pos + 1) s
      (* Keywords *)
    else if Str.string_match re_if s pos then Tok_If :: tok (pos + 2) s
    else if Str.string_match re_then s pos then Tok_Then :: tok (pos + 4) s
    else if Str.string_match re_else s pos then Tok_Else :: tok (pos + 4) s
    else if Str.string_match re_let s pos then Tok_Let :: tok (pos + 3) s
    else if Str.string_match re_rec s pos then Tok_Rec :: tok (pos + 3) s
    else if Str.string_match re_in s pos then Tok_In :: tok (pos + 2) s
    else if Str.string_match re_def s pos then Tok_Def :: tok (pos + 3) s
    else if Str.string_match re_fun s pos then Tok_Fun :: tok (pos + 3) s
    else if Str.string_match re_not s pos then Tok_Not :: tok (pos + 3) s
    else if Str.string_match re_true s pos then Tok_Bool true :: tok (pos + 4) s
    else if Str.string_match re_false s pos then
      Tok_Bool false :: tok (pos + 5) s (* Values *)
    else if Str.string_match re_negint s pos then
      let num = Str.matched_group 1 s in
      Tok_Int (-int_of_string num)
      :: tok (pos + String.length (Str.matched_string s)) s
    else if Str.string_match re_posint s pos then
      let num = Str.matched_string s in
      Tok_Int (int_of_string num) :: tok (pos + String.length num) s
    else if Str.string_match re_str s pos then
      let content = Str.matched_group 1 s in
      Tok_String content :: tok (pos + String.length (Str.matched_string s)) s
      (* Identifiers *)
    else if Str.string_match re_id s pos then
      let id = Str.matched_string s in
      Tok_ID id :: tok (pos + String.length id) s
    else failwith "error w lexing"
  in
  tok 0 str
