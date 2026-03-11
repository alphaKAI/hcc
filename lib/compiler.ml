open Core
open Ksexp
open MyUtil

type captureSource =
  | CaptureFromLocal of int
  | CaptureFromCapture of int
[@@deriving show, eq, ord]

type vmValue =
  | VValue of sexpObject
  | VFunc of vmFunction
[@@deriving show, eq, ord]
and vmFunction = {
  func_name: string;
  func_body: opCode list;
  arg_count: int;
  local_count: int;
  captures: captureSource list;
}
[@@deriving show, eq, ord]
and opCode =
  | OpPop
  | OpPush of vmValue
  | OpAllocLvars of int
  | OpGetLocal of int
  | OpGetLocalRef of int
  | OpSetLocal of int
  | OpSetArgLocal of int
  | OpAdd
  | OpSub
  | OpMul
  | OpDiv
  | OpMod
  | OpEq
  | OpNeq
  | OpLt
  | OpLeq
  | OpGt
  | OpGeq
  | OpJumpRel of int
  | OpReturn
  | OpJumpIfFalseRel of int
  | OpCallBuiltin of int * int
  | OpGetCapture of int
  | OpGetCaptureRef of int
  | OpSetCapture of int
  | OpRefLoad
  | OpRefStore
  | OpMakeClosure of vmFunction
  | OpCallValue of int
  | OpCallSelf of int
[@@deriving show, eq, ord]

let vmValue_kind = (function
    | VValue _ -> 0
    | VFunc _ -> 1 ) >> Int64.of_int

let opCode_kind = (function
    | OpPop -> 0
    | OpPush _ -> 1
    | OpAllocLvars _ -> 2
    | OpGetLocal _ -> 3
    | OpGetLocalRef _ -> 4
    | OpSetLocal _ -> 5
    | OpSetArgLocal _ -> 6
    | OpAdd -> 7
    | OpSub -> 8
    | OpMul -> 9
    | OpDiv -> 10
    | OpMod -> 11
    | OpEq -> 12
    | OpNeq -> 13
    | OpLt -> 14
    | OpLeq -> 15
    | OpGt -> 16
    | OpGeq -> 17
    | OpJumpRel _ -> 18
    | OpReturn -> 19
    | OpJumpIfFalseRel _ -> 20
    | OpCallBuiltin _ -> 21
    | OpGetCapture _ -> 22
    | OpGetCaptureRef _ -> 23
    | OpSetCapture _ -> 24
    | OpRefLoad -> 25
    | OpRefStore -> 26
    | OpMakeClosure _ -> 27
    | OpCallValue _ -> 28
    | OpCallSelf _ -> 29) >> Int64.of_int

let opCode_width (_: opCode) = 1

let opCodes_len = List.map ~f:opCode_width >> List.fold ~init:0 ~f:(fun k v -> k + v)

let fail_invalid ?(msg = None) =
  failwith @@
  match msg with
  | None -> "invalid source code given"
  | Some t -> Printf.sprintf "invalid source code given - %s" t

let compile_debug = false

let builtin_print = 0
let builtin_println = 1
let builtin_list = 2
let builtin_cons = 3
let builtin_car = 4
let builtin_cdr = 5
let builtin_is_empty = 6
let builtin_tuple = 7
let builtin_fst = 8
let builtin_snd = 9
let builtin_some = 10
let builtin_is_some = 11
let builtin_unwrap = 12

let option_none_symbol = "__option_none__"
let unit_symbol = "__unit__"
let lambda_counter = ref 0

let fresh_lambda_name () =
  let id = !lambda_counter in
  lambda_counter := id + 1;
  Printf.sprintf "__lambda_%d" id

let make_begin_expr exprs =
  match exprs with
  | [] -> fail_invalid ~msg:(Some "expected non-empty body")
  | [expr] -> expr
  | _ -> List (Symbol "begin" :: exprs)

let use_ml_subset_parser file_name =
  Filename.check_suffix file_name ".kml"

type varRef =
  | LocalRef of int
  | CaptureRef of int

type compileCtx = {
  parent: compileCtx option;
  locals: (string, int) Hashtbl.t;
  mutables: (string, bool) Hashtbl.t;
  captures: (string, int) Hashtbl.t;
  arities: (string, int) Hashtbl.t;
  mutable next_local: int;
  mutable capture_sources: captureSource list;
  self_name: string option;
  self_capture_source: captureSource option;
}

let new_ctx ?(parent = None) ?(self_name = None) ?(self_capture_source = None) () =
  {
    parent;
    locals = Hashtbl.create (module String);
    mutables = Hashtbl.create (module String);
    captures = Hashtbl.create (module String);
    arities = Hashtbl.create (module String);
    next_local = 0;
    capture_sources = [];
    self_name;
    self_capture_source;
  }

let declare_local ctx name ~is_mutable =
  match Hashtbl.find ctx.locals name with
  | Some idx ->
    Hashtbl.set ctx.mutables ~key:name ~data:is_mutable;
    idx
  | None ->
    let idx = ctx.next_local in
    ctx.next_local <- ctx.next_local + 1;
    Hashtbl.add_exn ctx.locals ~key:name ~data:idx;
    Hashtbl.add_exn ctx.mutables ~key:name ~data:is_mutable;
    idx

let rec resolve_mutability ctx name =
  match Hashtbl.find ctx.mutables name with
  | Some b -> Some b
  | None ->
    begin match ctx.parent with
      | None -> None
      | Some parent -> resolve_mutability parent name
    end

let declare_arity ctx name arity =
  Hashtbl.set ctx.arities ~key:name ~data:arity

let rec resolve_arity ctx name =
  match Hashtbl.find ctx.arities name with
  | Some arity -> Some arity
  | None ->
    begin match ctx.parent with
      | None -> None
      | Some parent -> resolve_arity parent name
    end

let rec update_bound_arity ctx name arity_opt =
  if Hashtbl.mem ctx.locals name then begin
    match arity_opt with
    | Some arity -> Hashtbl.set ctx.arities ~key:name ~data:arity
    | None -> Hashtbl.remove ctx.arities name
  end else
    match ctx.parent with
    | None -> ()
    | Some parent -> update_bound_arity parent name arity_opt

let add_capture ctx name source =
  match Hashtbl.find ctx.captures name with
  | Some idx -> idx
  | None ->
    let idx = List.length ctx.capture_sources in
    ctx.capture_sources <- ctx.capture_sources @ [source];
    Hashtbl.add_exn ctx.captures ~key:name ~data:idx;
    idx

let rec resolve_ref ctx name =
  match Hashtbl.find ctx.locals name with
  | Some idx -> LocalRef idx
  | None ->
    begin match Hashtbl.find ctx.captures name with
      | Some idx -> CaptureRef idx
      | None ->
        begin match ctx.parent with
          | None -> fail_invalid ~msg:(Some (Printf.sprintf "unbound symbol: %s" name))
          | Some parent ->
            let parent_ref = resolve_ref parent name in
            let capture_source =
              match parent_ref with
              | LocalRef idx -> CaptureFromLocal idx
              | CaptureRef idx -> CaptureFromCapture idx
            in
            let idx = add_capture ctx name capture_source in
            CaptureRef idx
        end
    end

let load_var = function
  | LocalRef idx -> OpGetLocal idx
  | CaptureRef idx -> OpGetCapture idx

let load_var_ref = function
  | LocalRef idx -> OpGetLocalRef idx
  | CaptureRef idx -> OpGetCaptureRef idx

let store_var = function
  | LocalRef idx -> OpSetLocal idx
  | CaptureRef idx -> OpSetCapture idx

let is_self_call_ref ctx name ref =
  match ctx.self_name, ctx.self_capture_source, ref with
  | Some self_name, Some expected_src, CaptureRef idx when String.equal name self_name ->
    begin match List.nth ctx.capture_sources idx with
      | Some actual_src -> [%equal: captureSource] actual_src expected_src
      | None -> false
    end
  | _ -> false

let partial_param_counter = ref 0

let fresh_partial_param_name () =
  let id = !partial_param_counter in
  partial_param_counter := id + 1;
  Printf.sprintf "__partial_arg_%d" id

let infer_known_arity_of_expr ctx = function
  | List (Symbol x :: xs) when String.equal x "fun" || String.equal x "fun-mut" ->
    begin match xs with
      | List arg_symbols :: _ -> Some (List.length arg_symbols)
      | _ -> None
    end
  | Symbol sym -> resolve_arity ctx sym
  | _ -> None

let make_left_assoc_apply callee args =
  List.fold args ~init:callee ~f:(fun acc arg -> List [acc; arg])

let build_partial_apply_expr symbol provided_args arity =
  let remain = arity - List.length provided_args in
  let extra_param_names = List.init remain ~f:(fun _ -> fresh_partial_param_name ()) in
  let extra_params = List.map extra_param_names ~f:(fun n -> Symbol n) in
  let full_args = provided_args @ extra_params in
  let body = List (Symbol symbol :: full_args) in
  List [Symbol "fun"; List extra_params; body]

let rec compile_expr ctx sexp =
  if compile_debug then
    Printf.printf "sexp: %s\n" @@ show_sexpObject sexp;

  match sexp with
  | Float _
  | Bool _
  | String _ -> [OpPush (VValue sexp)]
  | Quote q -> [OpPush (VValue q)]
  | Symbol sym when String.equal sym "true" -> [OpPush (VValue (Bool true))]
  | Symbol sym when String.equal sym "false" -> [OpPush (VValue (Bool false))]
  | Symbol sym when String.equal sym unit_symbol -> [OpPush (VValue (Symbol unit_symbol))]
  | Symbol sym when String.equal sym "nil" -> [OpPush (VValue (List []))]
  | Symbol sym when String.equal sym "none" -> [OpPush (VValue (Symbol option_none_symbol))]
  | Symbol sym -> [load_var @@ resolve_ref ctx sym]
  | List (Symbol x :: xs) when String.equal x "def-var" ->
    if List.length xs = 2 then
      let name = List.nth_exn xs 0 |> function
        | Symbol t -> t
        | _ -> fail_invalid ~msg:(Some "def-var<name>")
      and expr = List.nth_exn xs 1 in
      if String.equal name "_" then
        compile_expr ctx expr
      else
        let slot = declare_local ctx name ~is_mutable:false in
        begin match infer_known_arity_of_expr ctx expr with
          | Some arity -> declare_arity ctx name arity
          | None -> Hashtbl.remove ctx.arities name
        end;
        compile_expr ctx expr @ [OpSetLocal slot]
    else
      fail_invalid ~msg:(Some "def-var<arity>")
  | List (Symbol x :: xs) when String.equal x "def-var-mut" ->
    if List.length xs = 2 then
      let name = List.nth_exn xs 0 |> function
        | Symbol t -> t
        | _ -> fail_invalid ~msg:(Some "def-var-mut<name>")
      and expr = List.nth_exn xs 1 in
      let slot = declare_local ctx name ~is_mutable:true in
      begin match infer_known_arity_of_expr ctx expr with
        | Some arity -> declare_arity ctx name arity
        | None -> Hashtbl.remove ctx.arities name
      end;
      compile_expr ctx expr @ [OpSetLocal slot]
    else
      fail_invalid ~msg:(Some "def-var-mut<arity>")
  | List (Symbol x :: xs) when String.equal x "def-fun" ->
    if List.length xs = 3 then
      let func_name = List.nth_exn xs 0 |> function
        | Symbol v -> v
        | _ -> fail_invalid ~msg:(Some "def-fun<name>")
      and arg_symbols = List.nth_exn xs 1 |> function
        | List l -> l
        | _ -> fail_invalid ~msg:(Some "def-fun<args>")
      and body_expr = List.nth_exn xs 2 in

      let func_slot = declare_local ctx func_name ~is_mutable:false in
      let arity = List.length arg_symbols in
      declare_arity ctx func_name arity;
      let child = new_ctx ~parent:(Some ctx) ~self_name:(Some func_name)
          ~self_capture_source:(Some (CaptureFromLocal func_slot)) () in
      let arg_names = List.map arg_symbols ~f:(function
          | Symbol t -> t
          | _ -> fail_invalid ~msg:(Some "def-fun<arg>")
        ) in
      List.iter arg_names ~f:(fun arg_name ->
          ignore (declare_local child arg_name ~is_mutable:false));

      let body_code = compile_expr child body_expr in
      let arg_setup = List.mapi arg_names ~f:(fun i _ -> OpSetArgLocal i) in
      let func_body = [OpAllocLvars child.next_local] @ arg_setup @ body_code @ [OpReturn] in
      let vmf = {
        func_name;
        func_body;
        arg_count = arity;
        local_count = child.next_local;
        captures = child.capture_sources;
      } in
      [OpMakeClosure vmf; OpSetLocal func_slot]
    else
      fail_invalid ~msg:(Some "def-fun<arity>")
  | List (Symbol x :: xs) when String.equal x "fun" || String.equal x "fun-mut" ->
    if List.length xs >= 2 then
      let arg_symbols = List.nth_exn xs 0 |> function
        | List l -> l
        | _ -> fail_invalid ~msg:(Some "fun<args>")
      and body_expr = make_begin_expr (List.tl_exn xs) in
      let child = new_ctx ~parent:(Some ctx) () in
      let is_mut_fun = String.equal x "fun-mut" in
      let arg_names = List.map arg_symbols ~f:(function
          | Symbol t -> t
          | _ -> fail_invalid ~msg:(Some "fun<arg>")
        ) in
      List.iter arg_names ~f:(fun arg_name ->
          ignore (declare_local child arg_name ~is_mutable:is_mut_fun));

      let body_code = compile_expr child body_expr in
      let arg_setup = List.mapi arg_names ~f:(fun i _ -> OpSetArgLocal i) in
      let func_name = fresh_lambda_name () in
      let func_body = [OpAllocLvars child.next_local] @ arg_setup @ body_code @ [OpReturn] in
      let vmf = {
        func_name;
        func_body;
        arg_count = List.length arg_names;
        local_count = child.next_local;
        captures = child.capture_sources;
      } in
      [OpMakeClosure vmf]
    else
      fail_invalid ~msg:(Some "fun<arity>")
  | List (Symbol x :: xs) when String.equal x "let" ->
    if List.length xs >= 2 then
      let binding_exprs = List.nth_exn xs 0 |> function
        | List l -> l
        | _ -> fail_invalid ~msg:(Some "let<bindings>")
      and body_expr = make_begin_expr (List.tl_exn xs) in

      let rec desugar_let binds body tag =
        match binds with
        | [] -> body
        | bind :: rest ->
          let bind_name, bind_value = match bind with
            | List [Symbol name; value] -> name, value
            | _ -> fail_invalid ~msg:(Some "let<binding>")
          in
          let nested_body = desugar_let rest body tag in
          List [List [Symbol tag; List [Symbol bind_name]; nested_body]; bind_value]
      in
      compile_expr ctx (desugar_let binding_exprs body_expr "fun")
    else
      fail_invalid ~msg:(Some "let<arity>")
  | List (Symbol x :: xs) when String.equal x "let-mut" ->
    if List.length xs >= 2 then
      let binding_exprs = List.nth_exn xs 0 |> function
        | List l -> l
        | _ -> fail_invalid ~msg:(Some "let-mut<bindings>")
      and body_expr = make_begin_expr (List.tl_exn xs) in

      let rec desugar_let binds body =
        match binds with
        | [] -> body
        | bind :: rest ->
          let bind_name, bind_value = match bind with
            | List [Symbol name; value] -> name, value
            | _ -> fail_invalid ~msg:(Some "let-mut<binding>")
          in
          let nested_body = desugar_let rest body in
          List [List [Symbol "fun-mut"; List [Symbol bind_name]; nested_body]; bind_value]
      in
      compile_expr ctx (desugar_let binding_exprs body_expr)
    else
      fail_invalid ~msg:(Some "let-mut<arity>")
  | List (Symbol x :: xs) when String.equal x "if" ->
    if List.length xs >= 2 then
      let cond_ins = List.nth_exn xs 0 |> compile_expr ctx in
      let t_ins = List.nth_exn xs 1 |> compile_expr ctx in
      let t_len = opCodes_len t_ins in
      let skip_t = t_len + if List.length xs = 3 then opCode_width (OpJumpRel 0) else 0 in
      let base = cond_ins @ (OpJumpIfFalseRel skip_t :: t_ins) in
      if List.length xs = 3 then
        let f_ins = List.nth_exn xs 2 |> compile_expr ctx in
        let f_len = opCodes_len f_ins in
        base @ (OpJumpRel f_len :: f_ins)
      else
        base
    else
      fail_invalid ~msg:(Some "if")
  | List (Symbol x :: xs) when String.equal x "begin" ->
    List.map xs ~f:(compile_expr ctx) |> List.concat
  | List (Symbol x :: xs) when String.equal x "while" ->
    if List.length xs = 2 then
      let cond_ins = List.nth_exn xs 0 |> compile_expr ctx
      and body_ins = List.nth_exn xs 1 |> compile_expr ctx in
      let jump_back =
        -(opCodes_len body_ins + opCode_width (OpJumpRel 0)
          + opCodes_len cond_ins + opCode_width (OpJumpIfFalseRel 0)) in
      let loop_body = body_ins @ [OpJumpRel jump_back] in
      cond_ins @ (OpJumpIfFalseRel (opCodes_len loop_body) :: loop_body)
    else
      fail_invalid ~msg:(Some "while")
  | List (Symbol x :: xs) when String.equal x "for" ->
    if List.length xs = 4 then
      let init_ins = List.nth_exn xs 0 |> compile_expr ctx
      and cond_ins = List.nth_exn xs 1 |> compile_expr ctx
      and update_ins = List.nth_exn xs 2 |> compile_expr ctx
      and expr_ins = List.nth_exn xs 3 |> compile_expr ctx in
      let jump_back =
        -(opCodes_len cond_ins + opCode_width (OpJumpIfFalseRel 0)
          + opCodes_len expr_ins + opCodes_len update_ins + opCode_width (OpJumpRel 0)) in
      let block_ins = expr_ins @ update_ins @ [OpJumpRel jump_back] in
      init_ins @ cond_ins @ (OpJumpIfFalseRel (opCodes_len block_ins) :: block_ins)
    else
      fail_invalid ~msg:(Some "for")
  | List (Symbol x :: xs) when String.equal x "set" ->
    if List.length xs = 2 then
      let var_name = List.nth_exn xs 0 |> function
        | Symbol t -> t
        | _ -> fail_invalid ~msg:(Some "set<name>")
      and expr_ins = List.nth_exn xs 1 |> compile_expr ctx in
      begin match resolve_mutability ctx var_name with
        | Some true -> ()
        | Some false ->
          fail_invalid ~msg:(Some (Printf.sprintf "cannot assign immutable variable: %s" var_name))
        | None -> ()
      end;
      let var_ref = resolve_ref ctx var_name in
      update_bound_arity ctx var_name (infer_known_arity_of_expr ctx (List.nth_exn xs 1));
      expr_ins @ [store_var var_ref]
    else
      fail_invalid ~msg:(Some "set<arity>")
  | List (Symbol x :: xs) when String.equal x "ref-of" ->
    if List.length xs = 1 then
      let name = List.nth_exn xs 0 |> function
        | Symbol t -> t
        | _ -> fail_invalid ~msg:(Some "ref-of<name>")
      in
      [load_var_ref (resolve_ref ctx name)]
    else
      fail_invalid ~msg:(Some "ref-of<arity>")
  | List (Symbol x :: xs) when String.equal x "ref-of-mut" ->
    if List.length xs = 1 then
      let name = List.nth_exn xs 0 |> function
        | Symbol t -> t
        | _ -> fail_invalid ~msg:(Some "ref-of-mut<name>")
      in
      begin match resolve_mutability ctx name with
        | Some true -> [load_var_ref (resolve_ref ctx name)]
        | Some false ->
          fail_invalid ~msg:(Some (Printf.sprintf "&mut requires mutable binding: %s" name))
        | None ->
          fail_invalid ~msg:(Some (Printf.sprintf "unbound symbol for &mut: %s" name))
      end
    else
      fail_invalid ~msg:(Some "ref-of-mut<arity>")
  | List (Symbol x :: xs) when String.equal x "ref-get" ->
    if List.length xs = 1 then
      let ref_ins = List.nth_exn xs 0 |> compile_expr ctx in
      ref_ins @ [OpRefLoad]
    else
      fail_invalid ~msg:(Some "ref-get<arity>")
  | List (Symbol x :: xs) when String.equal x "ref-set" ->
    if List.length xs = 2 then
      let ref_ins = List.nth_exn xs 0 |> compile_expr ctx
      and value_ins = List.nth_exn xs 1 |> compile_expr ctx in
      ref_ins @ value_ins @ [OpRefStore]
    else
      fail_invalid ~msg:(Some "ref-set<arity>")
  | List (Symbol x :: xs) ->
    let args_code = List.map xs ~f:(compile_expr ctx) |> List.concat in
    begin match x with
      | "+" -> args_code @ [OpAdd]
      | "-" -> args_code @ [OpSub]
      | "*" -> args_code @ [OpMul]
      | "/" -> args_code @ [OpDiv]
      | "%" -> args_code @ [OpMod]
      | "==" -> args_code @ [OpEq]
      | "!=" -> args_code @ [OpNeq]
      | "<" -> args_code @ [OpLt]
      | "<=" -> args_code @ [OpLeq]
      | ">" -> args_code @ [OpGt]
      | ">=" -> args_code @ [OpGeq]
      | "list" -> args_code @ [OpCallBuiltin (builtin_list, List.length xs)]
      | "cons" -> args_code @ [OpCallBuiltin (builtin_cons, List.length xs)]
      | "car" -> args_code @ [OpCallBuiltin (builtin_car, List.length xs)]
      | "cdr" -> args_code @ [OpCallBuiltin (builtin_cdr, List.length xs)]
      | "is-empty" | "is_empty" ->
        args_code @ [OpCallBuiltin (builtin_is_empty, List.length xs)]
      | "tuple" -> args_code @ [OpCallBuiltin (builtin_tuple, List.length xs)]
      | "fst" -> args_code @ [OpCallBuiltin (builtin_fst, List.length xs)]
      | "snd" -> args_code @ [OpCallBuiltin (builtin_snd, List.length xs)]
      | "some" -> args_code @ [OpCallBuiltin (builtin_some, List.length xs)]
      | "is-some" | "is_some" ->
        args_code @ [OpCallBuiltin (builtin_is_some, List.length xs)]
      | "unwrap" -> args_code @ [OpCallBuiltin (builtin_unwrap, List.length xs)]
      | "print" -> args_code @ [OpCallBuiltin (builtin_print, List.length xs)]
      | "println" -> args_code @ [OpCallBuiltin (builtin_println, List.length xs)]
      | _ ->
        let argc = List.length xs in
        begin match resolve_arity ctx x with
          | Some arity when argc < arity ->
            compile_expr ctx (build_partial_apply_expr x xs arity)
          | Some arity when argc > arity ->
            let prefix = List.take xs arity
            and rest = List.drop xs arity in
            let first_call = List (Symbol x :: prefix) in
            compile_expr ctx (make_left_assoc_apply first_call rest)
          | _ ->
            let r = resolve_ref ctx x in
            if is_self_call_ref ctx x r then
              args_code @ [OpCallSelf argc]
            else
              let callee = [load_var r] in
              callee @ args_code @ [OpCallValue argc]
        end
    end
  | List (callee :: xs) ->
    let callee_code = compile_expr ctx callee
    and args_code = List.map xs ~f:(compile_expr ctx) |> List.concat in
    callee_code @ args_code @ [OpCallValue (List.length xs)]
  | List [] ->
    fail_invalid ~msg:(Some "empty list")
  | _ ->
    Printf.printf "given: %s\n" @@ show_sexpObject sexp;
    failwith "invalid source code given"

let compile_from_file file_name =
  let content = In_channel.read_all file_name in
  let parsed =
    if use_ml_subset_parser file_name then
      Ml_subset.parse_program content
    else
      sexp_parse content
  in
  lambda_counter := 0;
  partial_param_counter := 0;
  Type_infer.infer_program parsed;
  let root = new_ctx () in
  let body = List.map parsed ~f:(compile_expr root) |> List.concat in
  [OpAllocLvars root.next_local] @ body
