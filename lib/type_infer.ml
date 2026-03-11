open Core
open Ksexp

module IntSet = Int.Set
let unit_symbol = "__unit__"

type ty =
  | TyF64
  | TyBool
  | TyString
  | TySymbol
  | TyUnit
  | TyRef of ref_mutability * ty
  | TyList of ty
  | TyTuple of ty list
  | TyOption of ty
  | TyFun of ty list * ty
  | TyVar of tyvar ref
and ref_mutability =
  | RefImm
  | RefMut
and tyvar =
  | Unbound of int
  | Link of ty

type scheme = Scheme of int list * ty
type binding = {
  scheme: scheme;
  mutable_: bool;
}

type inferCtx = {
  parent: inferCtx option;
  vars: (string, binding) Hashtbl.t;
}

let type_var_counter = ref 0

let fail_type msg =
  failwith @@ "TypeError: " ^ msg

let rec prune ty =
  match ty with
  | TyVar ({contents = Link t} as r) ->
    let p = prune t in
    r := Link p;
    p
  | _ -> ty

let fresh_tyvar () =
  let id = !type_var_counter in
  type_var_counter := id + 1;
  TyVar (ref (Unbound id))

let rec ty_to_string ty =
  match prune ty with
  | TyF64 -> "f64"
  | TyBool -> "bool"
  | TyString -> "string"
  | TySymbol -> "symbol"
  | TyUnit -> "unit"
  | TyRef (RefImm, t) -> Printf.sprintf "(%s ref)" (ty_to_string t)
  | TyRef (RefMut, t) -> Printf.sprintf "(%s mut ref)" (ty_to_string t)
  | TyList t -> Printf.sprintf "(list %s)" (ty_to_string t)
  | TyTuple elems ->
    let elems_str = List.map elems ~f:ty_to_string |> String.concat ~sep:" * " in
    Printf.sprintf "(tuple %s)" elems_str
  | TyOption t -> Printf.sprintf "(option %s)" (ty_to_string t)
  | TyFun (args, ret) ->
    let args_str = List.map args ~f:ty_to_string |> String.concat ~sep:" * " in
    Printf.sprintf "(%s -> %s)" args_str (ty_to_string ret)
  | TyVar {contents = Unbound id} -> Printf.sprintf "'t%d" id
  | TyVar {contents = Link t} -> ty_to_string t

let rec occurs_check var_ref ty =
  match prune ty with
  | TyVar var_ref2 when phys_equal var_ref var_ref2 -> true
  | TyVar {contents = Link t} -> occurs_check var_ref t
  | TyRef (_, t) -> occurs_check var_ref t
  | TyList t -> occurs_check var_ref t
  | TyTuple elems -> List.exists elems ~f:(occurs_check var_ref)
  | TyOption t -> occurs_check var_ref t
  | TyFun (args, ret) ->
    List.exists args ~f:(occurs_check var_ref) || occurs_check var_ref ret
  | _ -> false

let rec unify lhs rhs =
  let lhs = prune lhs
  and rhs = prune rhs in
  if (match lhs, rhs with
      | TyVar r1, TyVar r2 -> phys_equal r1 r2
      | _ -> phys_equal lhs rhs) then
    ()
  else
    match lhs, rhs with
    | TyVar ({contents = Unbound _} as r), t
    | t, TyVar ({contents = Unbound _} as r) ->
      if occurs_check r t then
        fail_type @@ Printf.sprintf "recursive type: %s occurs in %s" (ty_to_string lhs)
          (ty_to_string rhs);
      r := Link t
    | TyF64, TyF64
    | TyBool, TyBool
    | TyString, TyString
    | TySymbol, TySymbol
    | TyUnit, TyUnit -> ()
    | TyRef (ml, l), TyRef (mr, r) ->
      if (match ml, mr with RefImm, RefImm | RefMut, RefMut -> false | _ -> true) then
        fail_type @@ Printf.sprintf "ref mutability mismatch: %s vs %s"
          (ty_to_string lhs) (ty_to_string rhs);
      unify l r
    | TyList l, TyList r -> unify l r
    | TyTuple l, TyTuple r ->
      if List.length l <> List.length r then
        fail_type @@ Printf.sprintf "tuple size mismatch: %d vs %d" (List.length l) (List.length r);
      List.iter2_exn l r ~f:unify
    | TyOption l, TyOption r -> unify l r
    | TyFun (l_args, l_ret), TyFun (r_args, r_ret) ->
      if List.length l_args <> List.length r_args then
        fail_type @@
        Printf.sprintf "function arity mismatch: %d vs %d" (List.length l_args) (List.length r_args);
      List.iter2_exn l_args r_args ~f:unify;
      unify l_ret r_ret
    | _ ->
      fail_type @@ Printf.sprintf "type mismatch: %s vs %s" (ty_to_string lhs) (ty_to_string rhs)

let rec free_tyvars_ty ty =
  match prune ty with
  | TyF64
  | TyBool
  | TyString
  | TySymbol
  | TyUnit -> IntSet.empty
  | TyRef (_, t) -> free_tyvars_ty t
  | TyList t
  | TyOption t -> free_tyvars_ty t
  | TyTuple elems ->
    List.fold elems ~init:IntSet.empty ~f:(fun acc e -> Set.union acc (free_tyvars_ty e))
  | TyFun (args, ret) ->
    List.fold args ~init:(free_tyvars_ty ret) ~f:(fun acc a -> Set.union acc (free_tyvars_ty a))
  | TyVar {contents = Unbound id} -> IntSet.singleton id
  | TyVar {contents = Link t} -> free_tyvars_ty t

let free_tyvars_scheme (Scheme (quantified, ty)) =
  Set.diff (free_tyvars_ty ty) (IntSet.of_list quantified)

let rec free_tyvars_ctx ctx =
  let here =
    Hashtbl.fold ctx.vars ~init:IntSet.empty ~f:(fun ~key:_ ~data:binding acc ->
        Set.union acc (free_tyvars_scheme binding.scheme)) in
  match ctx.parent with
  | None -> here
  | Some parent -> Set.union here (free_tyvars_ctx parent)

let generalize ctx ty =
  let quant = Set.diff (free_tyvars_ty ty) (free_tyvars_ctx ctx) |> Set.to_list in
  Scheme (quant, ty)

let instantiate (Scheme (quantified, ty)) =
  let subst = Hashtbl.create (module Int) in
  List.iter quantified ~f:(fun id -> Hashtbl.set subst ~key:id ~data:(fresh_tyvar ()));
  let rec inst t =
    match prune t with
    | TyF64 -> TyF64
    | TyBool -> TyBool
    | TyString -> TyString
    | TySymbol -> TySymbol
    | TyUnit -> TyUnit
    | TyRef (mut, elem) -> TyRef (mut, inst elem)
    | TyList elem -> TyList (inst elem)
    | TyTuple elems -> TyTuple (List.map elems ~f:inst)
    | TyOption elem -> TyOption (inst elem)
    | TyFun (args, ret) -> TyFun (List.map args ~f:inst, inst ret)
    | TyVar ({contents = Unbound id} as r) ->
      begin match Hashtbl.find subst id with
        | Some replacement -> replacement
        | None -> TyVar r
      end
    | TyVar {contents = Link linked} -> inst linked
  in
  inst ty

let new_infer_ctx ?(parent = None) () =
  {
    parent;
    vars = Hashtbl.create (module String);
  }

let rec infer_lookup_scheme ctx name =
  match Hashtbl.find ctx.vars name with
  | Some binding -> binding.scheme
  | None ->
    begin match ctx.parent with
      | Some parent -> infer_lookup_scheme parent name
      | None -> fail_type @@ Printf.sprintf "unbound symbol: %s" name
    end

let rec infer_lookup_binding ctx name =
  match Hashtbl.find ctx.vars name with
  | Some binding -> binding
  | None ->
    begin match ctx.parent with
      | Some parent -> infer_lookup_binding parent name
      | None -> fail_type @@ Printf.sprintf "unbound symbol: %s" name
    end

let infer_lookup_value ctx name =
  instantiate (infer_lookup_scheme ctx name)

let infer_lookup_settable ctx name =
  let binding = infer_lookup_binding ctx name in
  if not binding.mutable_ then
    fail_type @@ Printf.sprintf "cannot mutate immutable binding: %s" name;
  match binding.scheme with
  | Scheme ([], ty) -> ty
  | Scheme (_ :: _, _) -> fail_type @@ Printf.sprintf "cannot mutate polymorphic binding: %s" name

let infer_bind_scheme ctx name scheme ~mutable_ =
  Hashtbl.set ctx.vars ~key:name ~data:{ scheme; mutable_ }

let infer_bind_mono ctx name ty ~mutable_ =
  infer_bind_scheme ctx name (Scheme ([], ty)) ~mutable_

let infer_bind_poly ctx name ty ~mutable_ =
  infer_bind_scheme ctx name (generalize ctx ty) ~mutable_

let expect_arity name xs arity =
  if List.length xs <> arity then
    fail_type @@ Printf.sprintf "%s arity mismatch: expected %d, got %d" name arity (List.length xs)

let expect_binary name xs =
  expect_arity name xs 2

let apply_fun_ty_one callee_ty arg_ty =
  let callee_ty = prune callee_ty in
  match callee_ty with
  | TyFun (arg_tys, ret_ty) ->
    begin match arg_tys with
      | [] -> fail_type "cannot apply zero-argument function"
      | expected_arg :: rest_args ->
        unify expected_arg arg_ty;
        if List.is_empty rest_args then
          ret_ty
        else
          TyFun (rest_args, ret_ty)
    end
  | TyVar ({contents = Unbound _} as r) ->
    let expected_arg = fresh_tyvar ()
    and ret_ty = fresh_tyvar () in
    let fun_ty = TyFun ([expected_arg], ret_ty) in
    r := Link fun_ty;
    unify expected_arg arg_ty;
    ret_ty
  | _ ->
    fail_type @@ Printf.sprintf "expected function, got %s" (ty_to_string callee_ty)

let apply_fun_ty callee_ty arg_tys =
  List.fold arg_tys ~init:callee_ty ~f:(fun acc arg_ty -> apply_fun_ty_one acc arg_ty)

let make_begin_expr exprs =
  match exprs with
  | [] -> fail_type "expected non-empty body"
  | [expr] -> expr
  | _ -> List (Symbol "begin" :: exprs)

let rec infer_quoted sexp =
  match sexp with
  | Float _ -> TyF64
  | Bool _ -> TyBool
  | String _ -> TyString
  | Symbol _ -> TySymbol
  | List elems ->
    let elem_ty = fresh_tyvar () in
    List.iter elems ~f:(fun e -> unify elem_ty (infer_quoted e));
    TyList elem_ty
  | Object inner ->
    TyOption (infer_quoted inner)
  | Quote inner ->
    infer_quoted inner

let rec infer_expr ctx sexp =
  let infer_all xs = List.map xs ~f:(infer_expr ctx) in
  match sexp with
  | Float _ -> TyF64
  | Bool _ -> TyBool
  | String _ -> TyString
  | Quote q -> infer_quoted q
  | Symbol sym when String.equal sym "true" -> TyBool
  | Symbol sym when String.equal sym "false" -> TyBool
  | Symbol sym when String.equal sym unit_symbol -> TyUnit
  | Symbol sym when String.equal sym "nil" -> TyList (fresh_tyvar ())
  | Symbol sym when String.equal sym "none" -> TyOption (fresh_tyvar ())
  | Symbol sym -> infer_lookup_value ctx sym
  | List (Symbol x :: xs) when String.equal x "def-var" ->
    expect_arity "def-var" xs 2;
    let name = List.nth_exn xs 0 |> function
      | Symbol t -> t
      | _ -> fail_type "def-var expects symbol name"
    and expr = List.nth_exn xs 1 in
    let expr_ty = infer_expr ctx expr in
    if String.equal name "_" then
      ()
    else
      begin match Hashtbl.find ctx.vars name with
        | Some { scheme = Scheme ([], prev_ty); mutable_ = _ } -> unify prev_ty expr_ty
        | Some { scheme = Scheme (_ :: _, _); mutable_ = _ } ->
          fail_type @@ Printf.sprintf "cannot rebind polymorphic value: %s" name
        | None -> infer_bind_mono ctx name expr_ty ~mutable_:false
      end;
    TyUnit
  | List (Symbol x :: xs) when String.equal x "def-var-mut" ->
    expect_arity "def-var-mut" xs 2;
    let name = List.nth_exn xs 0 |> function
      | Symbol t -> t
      | _ -> fail_type "def-var-mut expects symbol name"
    and expr = List.nth_exn xs 1 in
    let expr_ty = infer_expr ctx expr in
    begin match Hashtbl.find ctx.vars name with
      | Some { scheme = Scheme ([], prev_ty); mutable_ = _ } -> unify prev_ty expr_ty
      | Some { scheme = Scheme (_ :: _, _); mutable_ = _ } ->
        fail_type @@ Printf.sprintf "cannot rebind polymorphic value: %s" name
      | None -> infer_bind_mono ctx name expr_ty ~mutable_:true
    end;
    TyUnit
  | List (Symbol x :: xs) when String.equal x "def-fun" ->
    expect_arity "def-fun" xs 3;
    let func_name = List.nth_exn xs 0 |> function
      | Symbol v -> v
      | _ -> fail_type "def-fun expects symbol name"
    and arg_symbols = List.nth_exn xs 1 |> function
      | List l -> l
      | _ -> fail_type "def-fun expects argument list"
    and body_expr = List.nth_exn xs 2 in
    if Hashtbl.mem ctx.vars func_name then
      fail_type @@ Printf.sprintf "def-fun redefinition not supported: %s" func_name;
    let arg_names = List.map arg_symbols ~f:(function
        | Symbol t -> t
        | _ -> fail_type "def-fun argument must be symbol"
      ) in
    let arg_tys = List.map arg_names ~f:(fun _ -> fresh_tyvar ()) in
    let ret_ty = fresh_tyvar () in
    let func_ty = TyFun (arg_tys, ret_ty) in
    infer_bind_mono ctx func_name func_ty ~mutable_:false;

    let child = new_infer_ctx ~parent:(Some ctx) () in
    List.iter2_exn arg_names arg_tys ~f:(fun n t -> infer_bind_mono child n t ~mutable_:false);
    let body_ty = infer_expr child body_expr in
    unify ret_ty body_ty;
    Hashtbl.remove ctx.vars func_name;
    infer_bind_poly ctx func_name func_ty ~mutable_:false;
    TyUnit
  | List (Symbol x :: xs) when String.equal x "fun" || String.equal x "fun-mut" ->
    if List.length xs < 2 then
      fail_type "fun arity mismatch";
    let arg_symbols = List.nth_exn xs 0 |> function
      | List l -> l
      | _ -> fail_type "fun expects argument list"
    and body_expr = make_begin_expr (List.tl_exn xs) in
    let arg_names = List.map arg_symbols ~f:(function
        | Symbol t -> t
        | _ -> fail_type "fun argument must be symbol"
      ) in
    let arg_tys = List.map arg_names ~f:(fun _ -> fresh_tyvar ()) in
    let is_mut_fun = String.equal x "fun-mut" in
    let child = new_infer_ctx ~parent:(Some ctx) () in
    List.iter2_exn arg_names arg_tys ~f:(fun n t -> infer_bind_mono child n t ~mutable_:is_mut_fun);
    let body_ty = infer_expr child body_expr in
    TyFun (arg_tys, body_ty)
  | List (Symbol x :: xs) when String.equal x "let" ->
    if List.length xs < 2 then
      fail_type "let arity mismatch";
    let binding_exprs = List.nth_exn xs 0 |> function
      | List l -> l
      | _ -> fail_type "let expects bindings list"
    and body_expr = make_begin_expr (List.tl_exn xs) in
    let child = new_infer_ctx ~parent:(Some ctx) () in
    List.iter binding_exprs ~f:(fun binding ->
        let bind_name, bind_expr = match binding with
          | List [Symbol n; e] -> n, e
          | _ -> fail_type "let binding must be (name expr)"
        in
        let bind_ty = infer_expr child bind_expr in
        infer_bind_poly child bind_name bind_ty ~mutable_:false);
    infer_expr child body_expr
  | List (Symbol x :: xs) when String.equal x "let-mut" ->
    if List.length xs < 2 then
      fail_type "let-mut arity mismatch";
    let binding_exprs = List.nth_exn xs 0 |> function
      | List l -> l
      | _ -> fail_type "let-mut expects bindings list"
    and body_expr = make_begin_expr (List.tl_exn xs) in
    let child = new_infer_ctx ~parent:(Some ctx) () in
    List.iter binding_exprs ~f:(fun binding ->
        let bind_name, bind_expr = match binding with
          | List [Symbol n; e] -> n, e
          | _ -> fail_type "let-mut binding must be (name expr)"
        in
        let bind_ty = infer_expr child bind_expr in
        infer_bind_mono child bind_name bind_ty ~mutable_:true);
    infer_expr child body_expr
  | List (Symbol x :: xs) when String.equal x "if" ->
    if List.length xs <> 2 && List.length xs <> 3 then
      fail_type "if arity mismatch";
    let cond_ty = infer_expr ctx (List.nth_exn xs 0) in
    unify cond_ty TyBool;
    let t_ty = infer_expr ctx (List.nth_exn xs 1) in
    if List.length xs = 3 then
      let f_ty = infer_expr ctx (List.nth_exn xs 2) in
      unify t_ty f_ty;
      t_ty
    else begin
      unify t_ty TyUnit;
      TyUnit
    end
  | List (Symbol x :: xs) when String.equal x "begin" ->
    begin match xs with
      | [] -> TyUnit
      | _ ->
        let tys = infer_all xs in
        List.last_exn tys
    end
  | List (Symbol x :: xs) when String.equal x "while" ->
    expect_arity "while" xs 2;
    let cond_ty = infer_expr ctx (List.nth_exn xs 0)
    and body_ty = infer_expr ctx (List.nth_exn xs 1) in
    unify cond_ty TyBool;
    unify body_ty TyUnit;
    TyUnit
  | List (Symbol x :: xs) when String.equal x "for" ->
    expect_arity "for" xs 4;
    let init_ty = infer_expr ctx (List.nth_exn xs 0)
    and cond_ty = infer_expr ctx (List.nth_exn xs 1)
    and update_ty = infer_expr ctx (List.nth_exn xs 2)
    and body_ty = infer_expr ctx (List.nth_exn xs 3) in
    unify init_ty TyUnit;
    unify cond_ty TyBool;
    unify update_ty TyUnit;
    unify body_ty TyUnit;
    TyUnit
  | List (Symbol x :: xs) when String.equal x "set" ->
    expect_arity "set" xs 2;
    let var_name = List.nth_exn xs 0 |> function
      | Symbol t -> t
      | _ -> fail_type "set expects symbol name"
    and expr = List.nth_exn xs 1 in
    let var_ty = infer_lookup_settable ctx var_name
    and expr_ty = infer_expr ctx expr in
    unify var_ty expr_ty;
    TyUnit
  | List (Symbol x :: xs) when String.equal x "ref-of" ->
    expect_arity "ref-of" xs 1;
    let name = List.nth_exn xs 0 |> function
      | Symbol t -> t
      | _ -> fail_type "ref-of expects symbol name"
    in
    let binding = infer_lookup_binding ctx name in
    let ty = instantiate binding.scheme in
    TyRef (RefImm, ty)
  | List (Symbol x :: xs) when String.equal x "ref-of-mut" ->
    expect_arity "ref-of-mut" xs 1;
    let name = List.nth_exn xs 0 |> function
      | Symbol t -> t
      | _ -> fail_type "ref-of-mut expects symbol name"
    in
    let binding = infer_lookup_binding ctx name in
    if not binding.mutable_ then
      fail_type @@ Printf.sprintf "&mut requires mutable binding: %s" name;
    let ty = instantiate binding.scheme in
    TyRef (RefMut, ty)
  | List (Symbol x :: xs) when String.equal x "ref-get" ->
    expect_arity "ref-get" xs 1;
    let ref_ty = infer_expr ctx (List.nth_exn xs 0) in
    begin match prune ref_ty with
      | TyRef (_, t) -> t
      | _ -> fail_type "ref-get expects reference"
    end
  | List (Symbol x :: xs) when String.equal x "ref-set" ->
    expect_arity "ref-set" xs 2;
    let ref_expr = List.nth_exn xs 0
    and value_expr = List.nth_exn xs 1 in
    let inner = fresh_tyvar () in
    let ref_ty = infer_expr ctx ref_expr
    and value_ty = infer_expr ctx value_expr in
    unify ref_ty (TyRef (RefMut, inner));
    unify value_ty inner;
    TyUnit
  | List (Symbol x :: xs) ->
    begin match x with
      | "+" | "-" | "*" | "/" | "%" ->
        expect_binary x xs;
        let l_ty = infer_expr ctx (List.nth_exn xs 0)
        and r_ty = infer_expr ctx (List.nth_exn xs 1) in
        unify l_ty TyF64;
        unify r_ty TyF64;
        TyF64
      | "<" | "<=" | ">" | ">=" ->
        expect_binary x xs;
        let l_ty = infer_expr ctx (List.nth_exn xs 0)
        and r_ty = infer_expr ctx (List.nth_exn xs 1) in
        unify l_ty r_ty;
        TyBool
      | "==" | "!=" ->
        expect_binary x xs;
        let l_ty = infer_expr ctx (List.nth_exn xs 0)
        and r_ty = infer_expr ctx (List.nth_exn xs 1) in
        unify l_ty r_ty;
        TyBool
      | "list" ->
        let elem_ty = fresh_tyvar () in
        List.iter xs ~f:(fun arg -> unify elem_ty (infer_expr ctx arg));
        TyList elem_ty
      | "cons" ->
        expect_arity "cons" xs 2;
        let head_ty = infer_expr ctx (List.nth_exn xs 0)
        and tail_ty = infer_expr ctx (List.nth_exn xs 1) in
        let elem_ty = fresh_tyvar () in
        unify head_ty elem_ty;
        unify tail_ty (TyList elem_ty);
        TyList elem_ty
      | "car" ->
        expect_arity "car" xs 1;
        let elem_ty = fresh_tyvar () in
        unify (infer_expr ctx (List.nth_exn xs 0)) (TyList elem_ty);
        elem_ty
      | "cdr" ->
        expect_arity "cdr" xs 1;
        let elem_ty = fresh_tyvar () in
        unify (infer_expr ctx (List.nth_exn xs 0)) (TyList elem_ty);
        TyList elem_ty
      | "is-empty" | "is_empty" ->
        expect_arity "is-empty/is_empty" xs 1;
        unify (infer_expr ctx (List.nth_exn xs 0)) (TyList (fresh_tyvar ()));
        TyBool
      | "tuple" ->
        TyTuple (infer_all xs)
      | "fst" ->
        expect_arity "fst" xs 1;
        let a = fresh_tyvar ()
        and b = fresh_tyvar () in
        unify (infer_expr ctx (List.nth_exn xs 0)) (TyTuple [a; b]);
        a
      | "snd" ->
        expect_arity "snd" xs 1;
        let a = fresh_tyvar ()
        and b = fresh_tyvar () in
        unify (infer_expr ctx (List.nth_exn xs 0)) (TyTuple [a; b]);
        b
      | "some" ->
        expect_arity "some" xs 1;
        TyOption (infer_expr ctx (List.nth_exn xs 0))
      | "is-some" | "is_some" ->
        expect_arity "is-some/is_some" xs 1;
        unify (infer_expr ctx (List.nth_exn xs 0)) (TyOption (fresh_tyvar ()));
        TyBool
      | "unwrap" ->
        expect_arity "unwrap" xs 1;
        let t = fresh_tyvar () in
        unify (infer_expr ctx (List.nth_exn xs 0)) (TyOption t);
        t
      | "print" | "println" ->
        ignore (infer_all xs);
        TyUnit
      | _ ->
        let callee_ty = infer_lookup_value ctx x in
        let arg_tys = infer_all xs in
        apply_fun_ty callee_ty arg_tys
    end
  | List (callee :: xs) ->
    let callee_ty = infer_expr ctx callee in
    let arg_tys = infer_all xs in
    apply_fun_ty callee_ty arg_tys
  | List [] ->
    fail_type "unsupported empty list"
  | _ ->
    fail_type @@ Printf.sprintf "unsupported expression: %s" (show_sexpObject sexp)

let infer_program parsed =
  type_var_counter := 0;
  let root = new_infer_ctx () in
  List.iter parsed ~f:(fun sexp -> ignore (infer_expr root sexp))

let%test "infer_program_ok_recursive_sum" =
  let src = "(def-fun sumto (n) (if (<= n 0) 0 (+ n (sumto (- n 1))))) (println (sumto 10))" in
  let parsed = sexp_parse src in
  try
    infer_program parsed;
    true
  with _ -> false

let%test "infer_program_fail_if_branch_mismatch" =
  let src = "(if true 1 false)" in
  let parsed = sexp_parse src in
  try
    infer_program parsed;
    false
  with Failure msg -> String.is_substring msg ~substring:"TypeError:"
   | _ -> false

let%test "infer_program_fail_call_arity_mismatch" =
  let src = "(def-fun id (x) x) (id 1 2)" in
  let parsed = sexp_parse src in
  try
    infer_program parsed;
    false
  with Failure msg -> String.is_substring msg ~substring:"TypeError:"
   | _ -> false

let%test "infer_program_fail_set_type_mismatch" =
  let src = "(def-var x 1) (set x true)" in
  let parsed = sexp_parse src in
  try
    infer_program parsed;
    false
  with Failure msg -> String.is_substring msg ~substring:"TypeError:"
   | _ -> false

let%test "infer_program_ok_list_tuple_option_symbol" =
  let src =
    "(def-var xs (list 1 2 3))
     (def-var ys (cons 0 xs))
     (def-var h (car ys))
     (def-var t (cdr ys))
     (def-var e (is-empty t))
     (def-var p (tuple 10 true))
     (def-var a (fst p))
     (def-var b (snd p))
     (def-var o (some 'sym))
     (def-var ok (is-some o))
     (def-var u (unwrap o))
     (println u)" in
  let parsed = sexp_parse src in
  try
    infer_program parsed;
    true
  with _ -> false

let%test "infer_program_ok_string_ops" =
  let src =
    "(def-var s \"hello\")
     (def-var ok (== s \"hello\"))
     (def-var ss (list \"a\" \"b\"))
     (def-var h (car ss))
     (println h)" in
  let parsed = sexp_parse src in
  try
    infer_program parsed;
    true
  with _ -> false

let%test "infer_program_fail_tuple_projection_non_tuple" =
  let src = "(def-var x 1) (fst x)" in
  let parsed = sexp_parse src in
  try
    infer_program parsed;
    false
  with Failure msg -> String.is_substring msg ~substring:"TypeError:"
   | _ -> false

let%test "infer_program_ok_fun_and_let_poly" =
  let src =
    "(println (let ((id (fun (x) x)))
               (if (id true) (id 1) 0)))
     (println ((fun (x) (+ x 1)) 41))" in
  let parsed = sexp_parse src in
  try
    infer_program parsed;
    true
  with _ -> false

let%test "infer_program_ok_partial_application" =
  let src =
    "(def-fun add (x y) (+ x y))
     (def-var inc (add 1))
     (println (inc 41))" in
  let parsed = sexp_parse src in
  try
    infer_program parsed;
    true
  with _ -> false

let%test "infer_program_fail_set_polymorphic_let" =
  let src = "(let ((id (fun (x) x))) (set id (fun (y) y)))" in
  let parsed = sexp_parse src in
  try
    infer_program parsed;
    false
  with Failure msg -> String.is_substring msg ~substring:"TypeError:"
   | _ -> false

let%test "infer_program_ok_mut_ref_ops" =
  let src =
    "(def-var-mut x 1)
     (def-var r (ref-of-mut x))
     (ref-set r 2)
     (println (ref-get r))" in
  let parsed = sexp_parse src in
  try
    infer_program parsed;
    true
  with _ -> false

let%test "infer_program_fail_ref_set_immutable_ref" =
  let src =
    "(def-var-mut x 1)
     (def-var r (ref-of x))
     (ref-set r 2)" in
  let parsed = sexp_parse src in
  try
    infer_program parsed;
    false
  with Failure msg -> String.is_substring msg ~substring:"TypeError:"
   | _ -> false
