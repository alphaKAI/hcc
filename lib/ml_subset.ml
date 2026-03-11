open Core
open Ksexp

type token =
  | TLet
  | TMut
  | TRec
  | TIn
  | TFun
  | TIf
  | TThen
  | TElse
  | TTrue
  | TFalse
  | TIdent of string
  | TQuoteSymbol of string
  | TNumber of float
  | TString of string
  | TLParen
  | TRParen
  | TComma
  | TArrow
  | TEqual
  | TPlus
  | TMinus
  | TStar
  | TSlash
  | TPercent
  | TAmp
  | TBang
  | TColonEqual
  | TLt
  | TLe
  | TGt
  | TGe
  | TEqEq
  | TNeq
  | TSemi
  | TSemiSemi
  | TNewline
  | TEOF

let fail_parse msg =
  failwith @@ "MlSubsetParseError: " ^ msg

let unit_symbol = "__unit__"

let is_ident_start = function
  | 'a' .. 'z'
  | 'A' .. 'Z'
  | '_' -> true
  | _ -> false

let is_ident_char = function
  | 'a' .. 'z'
  | 'A' .. 'Z'
  | '0' .. '9'
  | '_' -> true
  | _ -> false

let tokenize src =
  let len = String.length src in
  let rec lex i paren_depth acc =
    if i >= len then
      List.rev (TEOF :: acc)
    else
      let c = src.[i] in
      match c with
      | ' ' | '\t' | '\r' -> lex (i + 1) paren_depth acc
      | '\n' ->
        if paren_depth = 0 then
          lex (i + 1) paren_depth (TNewline :: acc)
        else
          lex (i + 1) paren_depth acc
      | '(' -> lex (i + 1) (paren_depth + 1) (TLParen :: acc)
      | ')' ->
        let next_depth = Int.max 0 (paren_depth - 1) in
        lex (i + 1) next_depth (TRParen :: acc)
      | ',' -> lex (i + 1) paren_depth (TComma :: acc)
      | ';' ->
        if i + 1 < len && Char.equal src.[i + 1] ';' then
          lex (i + 2) paren_depth (TSemiSemi :: acc)
        else
          lex (i + 1) paren_depth (TSemi :: acc)
      | '+' -> lex (i + 1) paren_depth (TPlus :: acc)
      | '-' ->
        if i + 1 < len && Char.equal src.[i + 1] '>' then
          lex (i + 2) paren_depth (TArrow :: acc)
        else
          lex (i + 1) paren_depth (TMinus :: acc)
      | '*' -> lex (i + 1) paren_depth (TStar :: acc)
      | '/' -> lex (i + 1) paren_depth (TSlash :: acc)
      | '%' -> lex (i + 1) paren_depth (TPercent :: acc)
      | '&' -> lex (i + 1) paren_depth (TAmp :: acc)
      | ':' ->
        if i + 1 < len && Char.equal src.[i + 1] '=' then
          lex (i + 2) paren_depth (TColonEqual :: acc)
        else
          fail_parse "unexpected ':'"
      | '=' ->
        if i + 1 < len && Char.equal src.[i + 1] '=' then
          lex (i + 2) paren_depth (TEqEq :: acc)
        else
          lex (i + 1) paren_depth (TEqual :: acc)
      | '!' ->
        if i + 1 < len && Char.equal src.[i + 1] '=' then
          lex (i + 2) paren_depth (TNeq :: acc)
        else
          lex (i + 1) paren_depth (TBang :: acc)
      | '<' ->
        if i + 1 < len && Char.equal src.[i + 1] '=' then
          lex (i + 2) paren_depth (TLe :: acc)
        else if i + 1 < len && Char.equal src.[i + 1] '>' then
          lex (i + 2) paren_depth (TNeq :: acc)
        else
          lex (i + 1) paren_depth (TLt :: acc)
      | '>' ->
        if i + 1 < len && Char.equal src.[i + 1] '=' then
          lex (i + 2) paren_depth (TGe :: acc)
        else
          lex (i + 1) paren_depth (TGt :: acc)
      | '"' ->
        let rec scan_string j =
          if j >= len then
            fail_parse "unterminated string literal"
          else if Char.equal src.[j] '"' then
            j
          else
            scan_string (j + 1) in
        let end_pos = scan_string (i + 1) in
        let text = String.sub src ~pos:(i + 1) ~len:(end_pos - i - 1) in
        lex (end_pos + 1) paren_depth (TString text :: acc)
      | '0' .. '9' ->
        let rec scan_num j =
          if j < len then
            match src.[j] with
            | '0' .. '9' | '.' -> scan_num (j + 1)
            | _ -> j
          else
            j in
        let j = scan_num (i + 1) in
        let text = String.sub src ~pos:i ~len:(j - i) in
        let n = Float.of_string text in
        lex j paren_depth (TNumber n :: acc)
      | '\'' ->
        if i + 1 >= len || not (is_ident_start src.[i + 1]) then
          fail_parse "quote expects symbol like 'name"
        else
          let rec scan_ident j =
            if j < len && is_ident_char src.[j] then
              scan_ident (j + 1)
            else
              j in
          let j = scan_ident (i + 2) in
          let ident = String.sub src ~pos:(i + 1) ~len:(j - i - 1) in
          lex j paren_depth (TQuoteSymbol ident :: acc)
      | _ when is_ident_start c ->
        let rec scan_ident j =
          if j < len && is_ident_char src.[j] then
            scan_ident (j + 1)
          else
            j in
        let j = scan_ident (i + 1) in
        let ident = String.sub src ~pos:i ~len:(j - i) in
        let tok = match ident with
          | "let" -> TLet
          | "mut" -> TMut
          | "rec" -> TRec
          | "in" -> TIn
          | "fun" -> TFun
          | "if" -> TIf
          | "then" -> TThen
          | "else" -> TElse
          | "true" -> TTrue
          | "false" -> TFalse
          | _ -> TIdent ident
        in
        lex j paren_depth (tok :: acc)
      | _ ->
        fail_parse @@ Printf.sprintf "unexpected character '%c'" c
  in
  lex 0 0 []

type parser_state = {
  tokens: token array;
  mutable pos: int;
}

let make_state tokens = {
  tokens = Array.of_list tokens;
  pos = 0;
}

let peek st =
  if st.pos < Array.length st.tokens then
    st.tokens.(st.pos)
  else
    TEOF

let peek_n st n =
  let pos = st.pos + n in
  if pos < Array.length st.tokens then
    st.tokens.(pos)
  else
    TEOF

let consume st =
  let tok = peek st in
  st.pos <- st.pos + 1;
  tok

let accept st expected =
  if Poly.equal (peek st) expected then begin
    ignore (consume st);
    true
  end else
    false

let expect st expected msg =
  if not (accept st expected) then
    fail_parse msg

let rec skip_newlines st =
  if accept st TNewline then
    skip_newlines st

let parse_ident st msg =
  match consume st with
  | TIdent name -> name
  | _ -> fail_parse msg

let make_call callee args =
  match args with
  | [] -> callee
  | _ -> List (callee :: args)

let make_bin op l r =
  List [Symbol op; l; r]

let rec parse_expr st =
  parse_seq_expr st

and parse_seq_expr st =
  let first = parse_assign_expr st in
  let rec gather rev_acc =
    if accept st TSemi then
      let next_expr = parse_assign_expr st in
      gather (next_expr :: rev_acc)
    else
      List.rev rev_acc
  in
  let exprs = gather [first] in
  match exprs with
  | [single] -> single
  | _ -> List (Symbol "begin" :: exprs)

and parse_assign_expr st =
  skip_newlines st;
  let lhs = parse_let_expr st in
  if accept st TColonEqual then
    let rhs = parse_assign_expr st in
    List [Symbol "ref-set"; lhs; rhs]
  else
    lhs

and parse_let_expr st =
  skip_newlines st;
  if accept st TLet then begin
    let is_rec = accept st TRec in
    let is_mut = accept st TMut in
    if is_rec && is_mut then
      fail_parse "let rec mut is not supported";
    let name = parse_ident st "let expects identifier" in
    let rec parse_params acc unit_idx =
      match peek st with
      | TIdent param ->
        ignore (consume st);
        parse_params (param :: acc) unit_idx
      | TLParen when Poly.equal (peek_n st 1) TRParen ->
        ignore (consume st);
        ignore (consume st);
        parse_params (Printf.sprintf "__unit_param_%d" unit_idx :: acc) (unit_idx + 1)
      | _ -> List.rev acc
    in
    let params = parse_params [] 0 in
    if is_mut && not (List.is_empty params) then
      fail_parse "let mut function form is not supported";
    expect st TEqual "let expects '='";
    skip_newlines st;
    let bind_expr = parse_expr st in
    expect st TIn "let expression expects 'in'";
    skip_newlines st;
    let body_expr = parse_expr st in
    if is_rec then
      fail_parse "expression-level let rec is not supported yet";
    let bind_value =
      if List.is_empty params then
        bind_expr
      else
        List [Symbol "fun"; List (List.map params ~f:(fun p -> Symbol p)); bind_expr]
    in
    let let_tag = if is_mut then "let-mut" else "let" in
    List [Symbol let_tag; List [List [Symbol name; bind_value]]; body_expr]
  end else
    parse_if_expr st

and parse_if_expr st =
  skip_newlines st;
  if accept st TIf then begin
    let cond = parse_expr st in
    expect st TThen "if expects 'then'";
    skip_newlines st;
    let then_expr = parse_expr st in
    expect st TElse "if expects 'else'";
    skip_newlines st;
    let else_expr = parse_expr st in
    List [Symbol "if"; cond; then_expr; else_expr]
  end else
    parse_fun_expr st

and parse_fun_expr st =
  skip_newlines st;
  if accept st TFun then begin
    let rec parse_params acc unit_idx =
      match peek st with
      | TIdent name ->
        ignore (consume st);
        parse_params (name :: acc) unit_idx
      | TLParen when Poly.equal (peek_n st 1) TRParen ->
        ignore (consume st);
        ignore (consume st);
        parse_params (Printf.sprintf "__unit_param_%d" unit_idx :: acc) (unit_idx + 1)
      | _ -> List.rev acc
    in
    let params = parse_params [] 0 in
    expect st TArrow "fun expects '->'";
    skip_newlines st;
    let body = parse_expr st in
    List [Symbol "fun"; List (List.map params ~f:(fun p -> Symbol p)); body]
  end else
    parse_cmp_expr st

and parse_cmp_expr st =
  let lhs = parse_add_expr st in
  let rec loop left =
    match peek st with
    | TEqual ->
      ignore (consume st);
      let right = parse_add_expr st in
      loop (make_bin "==" left right)
    | TEqEq ->
      ignore (consume st);
      let right = parse_add_expr st in
      loop (make_bin "==" left right)
    | TNeq ->
      ignore (consume st);
      let right = parse_add_expr st in
      loop (make_bin "!=" left right)
    | TLt ->
      ignore (consume st);
      let right = parse_add_expr st in
      loop (make_bin "<" left right)
    | TLe ->
      ignore (consume st);
      let right = parse_add_expr st in
      loop (make_bin "<=" left right)
    | TGt ->
      ignore (consume st);
      let right = parse_add_expr st in
      loop (make_bin ">" left right)
    | TGe ->
      ignore (consume st);
      let right = parse_add_expr st in
      loop (make_bin ">=" left right)
    | _ -> left
  in
  loop lhs

and parse_add_expr st =
  let lhs = parse_mul_expr st in
  let rec loop left =
    match peek st with
    | TPlus ->
      ignore (consume st);
      let right = parse_mul_expr st in
      loop (make_bin "+" left right)
    | TMinus ->
      ignore (consume st);
      let right = parse_mul_expr st in
      loop (make_bin "-" left right)
    | _ -> left
  in
  loop lhs

and parse_mul_expr st =
  let lhs = parse_app_expr st in
  let rec loop left =
    match peek st with
    | TStar ->
      ignore (consume st);
      let right = parse_app_expr st in
      loop (make_bin "*" left right)
    | TSlash ->
      ignore (consume st);
      let right = parse_app_expr st in
      loop (make_bin "/" left right)
    | TPercent ->
      ignore (consume st);
      let right = parse_app_expr st in
      loop (make_bin "%" left right)
    | _ -> left
  in
  loop lhs

and can_start_atom = function
  | TIdent _
  | TQuoteSymbol _
  | TNumber _
  | TString _
  | TTrue
  | TFalse
  | TAmp
  | TBang
  | TLParen -> true
  | _ -> false

and parse_app_expr st =
  let head = parse_atom st in
  let rec loop callee args =
    if can_start_atom (peek st) then
      let arg = parse_atom st in
      loop callee (args @ [arg])
    else
      make_call callee args
  in
  loop head []

and parse_atom st =
  match consume st with
  | TIdent name -> Symbol name
  | TAmp ->
    let is_mut = accept st TMut in
    let name = parse_ident st "& expects identifier" in
    let op = if is_mut then "ref-of-mut" else "ref-of" in
    List [Symbol op; Symbol name]
  | TBang ->
    let target = parse_atom st in
    List [Symbol "ref-get"; target]
  | TQuoteSymbol sym -> Quote (Symbol sym)
  | TNumber n -> Float n
  | TString s -> String s
  | TTrue -> Bool true
  | TFalse -> Bool false
  | TLParen ->
    if accept st TRParen then
      Symbol unit_symbol
    else
      let first = parse_expr st in
      if accept st TComma then begin
        let rec parse_more rev_elems =
          let next_expr = parse_expr st in
          let rev_elems = next_expr :: rev_elems in
          if accept st TComma then
            parse_more rev_elems
          else
            List.rev rev_elems
        in
        let elems = parse_more [first] in
        expect st TRParen "missing ')' after tuple literal";
        List (Symbol "tuple" :: elems)
      end else begin
        expect st TRParen "missing ')'";
        first
      end
  | _ ->
    fail_parse "unexpected token in expression"

let parse_toplevel_let st =
  skip_newlines st;
  expect st TLet "internal parser error: expected let";
  let is_rec = accept st TRec in
  let is_mut = accept st TMut in
  if is_rec && is_mut then
    fail_parse "let rec mut is not supported";
  let name = parse_ident st "let expects identifier" in
  let rec parse_params acc unit_idx =
    match peek st with
    | TIdent param ->
      ignore (consume st);
      parse_params (param :: acc) unit_idx
    | TLParen when Poly.equal (peek_n st 1) TRParen ->
      ignore (consume st);
      ignore (consume st);
      parse_params (Printf.sprintf "__unit_param_%d" unit_idx :: acc) (unit_idx + 1)
    | _ -> List.rev acc
  in
  let params = parse_params [] 0 in
  if is_mut && not (List.is_empty params) then
    fail_parse "let mut function form is not supported";
  expect st TEqual "let expects '='";
  skip_newlines st;
  let rhs = parse_expr st in
  if is_rec && List.is_empty params then
    fail_parse "let rec value without function parameters is not supported";
  if is_rec || not (List.is_empty params) then
    let body =
      if List.is_empty params then
        rhs
      else
        rhs
    in
    List [Symbol "def-fun"; Symbol name; List (List.map params ~f:(fun p -> Symbol p)); body]
  else if is_mut then
    List [Symbol "def-var-mut"; Symbol name; rhs]
  else
    List [Symbol "def-var"; Symbol name; rhs]

let parse_program src =
  let st = tokenize src |> make_state in
  let rec skip_separators () =
    if accept st TSemiSemi || accept st TSemi || accept st TNewline then
      skip_separators ()
  in
  let rec parse_items acc =
    skip_separators ();
    match peek st with
    | TEOF -> List.rev acc
    | TLet ->
      let item = parse_toplevel_let st in
      skip_separators ();
      parse_items (item :: acc)
    | _ ->
      let item = parse_expr st in
      skip_separators ();
      parse_items (item :: acc)
  in
  parse_items []

let%test "parse_program_toplevel_fun_and_call" =
  let src = "let add x y = x + y\nlet _ = println (add 1 2)" in
  let parsed = parse_program src in
  match parsed with
  | [List (Symbol "def-fun" :: _); List (Symbol "def-var" :: _)] -> true
  | _ -> false

let%test "parse_program_let_in_and_fun" =
  let src = "let _ = println (let id = fun x -> x in id \"ok\")" in
  let parsed = parse_program src in
  match parsed with
  | [List [Symbol "def-var"; Symbol "_"; List (Symbol "println" :: [List (Symbol "let" :: _)])]] ->
    true
  | _ -> false

let%test "parse_program_tuple_quote_and_unit_call" =
  let src = "let f x () = x\nlet _ = println (f 42 ())\nlet p = (10, 20)\nlet _ = println (fst p)" in
  let parsed = parse_program src in
  match parsed with
  | [List (Symbol "def-fun" :: _); List (Symbol "def-var" :: _); List (Symbol "def-var" :: _); List (Symbol "def-var" :: _)] ->
    true
  | _ -> false

let%test "parse_program_mut_and_ref" =
  let src = "let mut x = 1\nlet r = &mut x\nr := 2\nlet _ = println (!r)" in
  let parsed = parse_program src in
  let head_symbol = function
    | List (Symbol s :: _) -> Some s
    | _ -> None
  in
  match parsed with
  | [first; second; third; fourth] ->
    Option.equal String.equal (head_symbol first) (Some "def-var-mut")
    && Option.equal String.equal (head_symbol second) (Some "def-var")
    && Option.equal String.equal (head_symbol third) (Some "ref-set")
    && Option.equal String.equal (head_symbol fourth) (Some "def-var")
  | _ -> false
