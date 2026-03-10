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
  | OpSetCapture of int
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
    | OpSetLocal _ -> 4
    | OpSetArgLocal _ -> 5
    | OpAdd -> 6
    | OpSub -> 7
    | OpMul -> 8
    | OpDiv -> 9
    | OpMod -> 10
    | OpEq -> 11
    | OpNeq -> 12
    | OpLt -> 13
    | OpLeq -> 14
    | OpGt -> 15
    | OpGeq -> 16
    | OpJumpRel _ -> 17
    | OpReturn -> 18
    | OpJumpIfFalseRel _ -> 19
    | OpCallBuiltin _ -> 20
    | OpGetCapture _ -> 21
    | OpSetCapture _ -> 22
    | OpMakeClosure _ -> 23
    | OpCallValue _ -> 24
    | OpCallSelf _ -> 25) >> Int64.of_int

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

type varRef =
  | LocalRef of int
  | CaptureRef of int

type compileCtx = {
  parent: compileCtx option;
  locals: (string, int) Hashtbl.t;
  captures: (string, int) Hashtbl.t;
  mutable next_local: int;
  mutable capture_sources: captureSource list;
  self_name: string option;
  self_capture_source: captureSource option;
}

let new_ctx ?(parent = None) ?(self_name = None) ?(self_capture_source = None) () =
  {
    parent;
    locals = Hashtbl.create (module String);
    captures = Hashtbl.create (module String);
    next_local = 0;
    capture_sources = [];
    self_name;
    self_capture_source;
  }

let declare_local ctx name =
  match Hashtbl.find ctx.locals name with
  | Some idx -> idx
  | None ->
    let idx = ctx.next_local in
    ctx.next_local <- ctx.next_local + 1;
    Hashtbl.add_exn ctx.locals ~key:name ~data:idx;
    idx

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

let rec compile_expr ctx sexp =
  if compile_debug then
    Printf.printf "sexp: %s\n" @@ show_sexpObject sexp;

  match sexp with
  | Float _
  | Bool _
  | String _ -> [OpPush (VValue sexp)]
  | Symbol sym when String.equal sym "true" -> [OpPush (VValue (Bool true))]
  | Symbol sym when String.equal sym "false" -> [OpPush (VValue (Bool false))]
  | Symbol sym -> [load_var @@ resolve_ref ctx sym]
  | List (Symbol x :: xs) when String.equal x "def-var" ->
    if List.length xs = 2 then
      let name = List.nth_exn xs 0 |> function
        | Symbol t -> t
        | _ -> fail_invalid ~msg:(Some "def-var<name>")
      and expr = List.nth_exn xs 1 in
      let slot = declare_local ctx name in
      compile_expr ctx expr @ [OpSetLocal slot]
    else
      fail_invalid ~msg:(Some "def-var<arity>")
  | List (Symbol x :: xs) when String.equal x "def-fun" ->
    if List.length xs = 3 then
      let func_name = List.nth_exn xs 0 |> function
        | Symbol v -> v
        | _ -> fail_invalid ~msg:(Some "def-fun<name>")
      and arg_symbols = List.nth_exn xs 1 |> function
        | List l -> l
        | _ -> fail_invalid ~msg:(Some "def-fun<args>")
      and body_expr = List.nth_exn xs 2 in

      let func_slot = declare_local ctx func_name in
      let child = new_ctx ~parent:(Some ctx) ~self_name:(Some func_name)
          ~self_capture_source:(Some (CaptureFromLocal func_slot)) () in
      let arg_names = List.map arg_symbols ~f:(function
          | Symbol t -> t
          | _ -> fail_invalid ~msg:(Some "def-fun<arg>")
        ) in
      List.iter arg_names ~f:(fun arg_name -> ignore (declare_local child arg_name));

      let body_code = compile_expr child body_expr in
      let arg_setup = List.mapi arg_names ~f:(fun i _ -> OpSetArgLocal i) in
      let func_body = [OpAllocLvars child.next_local] @ arg_setup @ body_code @ [OpReturn] in
      let vmf = {
        func_name;
        func_body;
        arg_count = List.length arg_names;
        local_count = child.next_local;
        captures = child.capture_sources;
      } in
      [OpMakeClosure vmf; OpSetLocal func_slot]
    else
      fail_invalid ~msg:(Some "def-fun<arity>")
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
      let var_ref = resolve_ref ctx var_name in
      expr_ins @ [store_var var_ref]
    else
      fail_invalid ~msg:(Some "set<arity>")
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
      | "print" -> args_code @ [OpCallBuiltin (builtin_print, List.length xs)]
      | "println" -> args_code @ [OpCallBuiltin (builtin_println, List.length xs)]
      | _ ->
        let r = resolve_ref ctx x in
        if is_self_call_ref ctx x r then
          args_code @ [OpCallSelf (List.length xs)]
        else
          let callee = [load_var r] in
          callee @ args_code @ [OpCallValue (List.length xs)]
    end
  | _ ->
    Printf.printf "given: %s\n" @@ show_sexpObject sexp;
    failwith "invalid source code given"

let compile_from_file file_name =
  let content = In_channel.read_all file_name in
  let parsed = sexp_parse content in
  let root = new_ctx () in
  let body = List.map parsed ~f:(compile_expr root) |> List.concat in
  [OpAllocLvars root.next_local] @ body
