module SPrint = Print
open Shared_ast
open Ast
open Catala_utils
module R = Catala_runtime

type env_key = Var of VarName.t | Func of FuncName.t

let format_key fmt = function
  | Var v -> VarName.format fmt v
  | Func v -> FuncName.format fmt v

module Env : Map.S with type key = env_key = struct
  include Map.Make (struct
    type t = env_key

    let compare l r =
      match l, r with
      | Var v, Var v' -> VarName.compare v v'
      | Func f, Func f' -> FuncName.compare f f'
      | Var _, Func _ -> -1
      | Func _, Var _ -> 1

    let format = format_key
  end)

  let add k v e =
    update k
      (function
        | None -> Some v
        | Some _ ->
          Message.error ~internal:true "already bound variable %a" format_key k)
      e
end

type value = R.Value.t
type env = value Env.t

exception Return of (value * Pos.t)
exception Error of R.error

let lookup_var env v = Env.find v env
let absent_v = R.Value.V (R.Optional.rtype Unit, Absent)

let get_bool : value -> bool = function
  | R.Value.V (Bool, b) -> b
  | _ -> Message.error "unexpected non-boolean value"

let app_magic (f : 'a) (args : value list) : value =
  let f : value list -> value = Obj.magic f in
  f args

let rec runtime_to_val : decl_ctx -> env -> typ -> Obj.t -> value =
 fun ctx env ty o ->
  match Mark.remove ty with
  | TLit TBool -> V (Bool, Obj.obj o)
  | TLit TUnit -> V (Unit, ())
  | TLit TInt -> V (Integer, Obj.obj o)
  | TLit TRat -> V (Decimal, Obj.obj o)
  | TLit TMoney -> V (Money, Obj.obj o)
  | TLit TDate -> V (Date, Obj.obj o)
  | TLit TDuration -> V (Duration, Obj.obj o)
  | TLit TPos ->
    let rpos : R.code_location = Obj.obj o in
    V (Position, rpos)
  | TTuple ts ->
    V
      ( Tuple Fun.id,
        List.map2 (runtime_to_val ctx env) ts (Array.to_list (Obj.obj o)) )
  | TStruct name ->
    let fields =
      StructName.Map.find name ctx.ctx_structs |> StructField.Map.bindings
    in
    let fields =
      List.map2
        (fun o (fld, ty) ->
          StructField.to_string fld, runtime_to_val ctx env ty o)
        (Array.to_list (Obj.obj o))
        fields
    in
    V (Struct { name = StructName.to_string name; fields = Fun.id }, fields)
  | TEnum name -> (
    let cons_map = EnumName.Map.find name ctx.ctx_enums in
    let tag = Obj.tag o in
    if tag = Obj.int_tag then
      (* constant constructor case *)
      let exception Found of int * EnumConstructor.t in
      match
        EnumConstructor.Map.fold
          (fun cons ty (i, skip) ->
            match ty with
            | TLit TUnit, _ ->
              if skip = 0 then raise (Found (i, cons)) else succ i, skip - 1
            | _ -> succ i, skip)
          cons_map
          (0, (Obj.obj o : int))
      with
      | _ -> assert false
      | exception Found (idx, cons) ->
        V
          ( Enum { name = EnumName.to_string name; constr = Fun.id },
            (idx, EnumConstructor.to_string cons, None) )
    else
      (* non-constant constructor *)
      let exception Found of int * EnumConstructor.t * typ in
      match
        EnumConstructor.Map.fold
          (fun cons ty (i, skip) ->
            match ty with
            | TLit TUnit, _ -> succ i, skip
            | _ ->
              if skip = 0 then raise (Found (i, cons, ty)) else succ i, skip - 1)
          cons_map
          (0, tag - Obj.first_non_constant_constructor_tag)
      with
      | _ ->
        Message.error "[runtime_to_val] did not find constructor %d of enum %a"
          tag EnumName.format name
      | exception Found (idx, cons, ty) ->
        let payload =
          Obj.field o 0
          (* Arity is always 1 in the runtime *)
        in
        let e = runtime_to_val ctx env ty payload in
        V
          ( Enum { name = EnumName.to_string name; constr = Fun.id },
            (idx, EnumConstructor.to_string cons, Some e) ))
  | TOption ty -> (
    if Obj.is_int o then
      (* constant constructor => None case *)
      absent_v
    else
      (* Some case *)
      match runtime_to_val ctx env ty (Obj.field o 0) with
      | V (rt, e) -> V (R.Optional.rtype rt, R.Optional.Present e))
  | TClosureEnv ->
    (* By construction, a closure environment can only be consumed from the same
       scope where it was built (compiled or not) ; for this reason, we can
       safely avoid converting in depth here *)
    Obj.obj o
  | TArray ty ->
    V (Array Fun.id, Array.map (runtime_to_val ctx env ty) (Obj.obj o))
  | TArrow (targs, tret) ->
    let f (args : value list) : value =
      List.fold_left2
        (fun fobj targ arg ->
          let arg = val_to_runtime env ctx targ arg in
          let f : Obj.t -> Obj.t = Obj.obj fobj in
          f arg)
        o targs args
      |> runtime_to_val ctx env tret
    in
    V (Function, f)
  | TDefault ty -> (
    match (Obj.obj o : 'a R.Optional.t) with
    | R.Optional.Absent -> absent_v
    | R.Optional.Present o -> (
      match runtime_to_val ctx env ty o with
      | V (Tuple f, tup) ->
        V (R.Optional.rtype (Tuple f), R.Optional.Present tup)
      | _ -> assert false))
  | TForAll tb ->
    let _v, ty = Bindlib.unmbind tb in
    runtime_to_val ctx env ty o
  | TVar _ ->
    (* A type variable being an unresolved type, it can't be deconstructed, so
       we can let it pass through. *)
    Obj.obj o
  | TAbstract _ -> Obj.obj o
  | TError -> assert false

and val_to_runtime : env -> decl_ctx -> typ -> value -> Obj.t =
 fun env ctx ty v ->
  match Mark.remove ty, v with
  | TLit TBool, V (Bool, b) -> Obj.repr b
  | TLit TUnit, V (Unit, ()) -> Obj.repr ()
  | TLit TInt, V (Integer, i) -> Obj.repr i
  | TLit TRat, V (Decimal, r) -> Obj.repr r
  | TLit TMoney, V (Money, m) -> Obj.repr m
  | TLit TDate, V (Date, t) -> Obj.repr t
  | TLit TDuration, V (Duration, d) -> Obj.repr d
  | TLit TPos, V (Position, p) -> Obj.repr p
  | TTuple ts, V (Tuple f, x) ->
    List.map2 (val_to_runtime env ctx) ts (f x) |> Array.of_list |> Obj.repr
  | TStruct name1, V (Struct { name; fields }, x) ->
    assert (name = StructName.to_string name1);
    let fld_tys = StructName.Map.find name1 ctx.ctx_structs in
    Seq.map2
      (fun (_, ty) (_, v) -> val_to_runtime env ctx ty v)
      (StructField.Map.to_seq fld_tys)
      (List.to_seq (fields x))
    |> Array.of_seq
    |> Obj.repr
  | TEnum name1, V (Enum { name = _; constr }, e) -> (
    let cons_map = EnumName.Map.find name1 ctx.ctx_enums in
    let _idx, constr_s, e = constr e in
    let cons, cons_ty =
      EnumConstructor.Map.bindings cons_map
      |> List.find (fun (c, _v) -> EnumConstructor.to_string c = constr_s)
    in
    match cons_ty with
    | TLit TUnit, _ -> (
      let exception
        (* Constant constructor case *)
          Found of
          int
        in
      match
        EnumConstructor.Map.fold
          (fun c ty n ->
            if EnumConstructor.equal c cons then raise (Found n)
            else match ty with TLit TUnit, _ -> n + 1 | _ -> n)
          cons_map 0
      with
      | _ -> assert false
      | exception Found constant_tag -> Obj.repr constant_tag)
    | ty -> (
      let exception
        (* Non-constant constructor *)
          Found of
          int
        in
      match
        EnumConstructor.Map.fold
          (fun c ty n ->
            if EnumConstructor.equal c cons then raise (Found n)
            else match ty with TLit TUnit, _ -> n | _ -> n + 1)
          cons_map Obj.first_non_constant_constructor_tag
      with
      | _ -> assert false
      | exception Found tag ->
        let field = val_to_runtime env ctx ty (Option.get e) in
        let o = Obj.with_tag tag (Obj.repr (Some ())) in
        Obj.set_field o 0 field;
        o))
  | TOption ty, V (Enum { constr; _ }, e) -> (
    match constr e with
    | 0, _, None -> Obj.repr None
    | 1, _, Some e -> Obj.repr (Some (val_to_runtime env ctx ty e))
    | _ -> assert false)
  | TArray ty, V (Array f, es) ->
    Array.map (fun e -> val_to_runtime env ctx ty (f e)) es |> Obj.repr
  | TArrow (targs, tret), V (Function, f) ->
    (* we want something like [fun args -> val_to_runtime (eval_expr
       ctx (EApp (v, args)))] but in curried form *)
    let rec curry acc = function
      | [] ->
        let args = List.rev acc in
        val_to_runtime env ctx tret (app_magic f args)
      | targ :: targs ->
        Obj.repr (fun x -> curry (runtime_to_val ctx env targ x :: acc) targs)
    in
    curry [] targs
  | TDefault _ty, _ -> assert false
  | TForAll tb, _ ->
    let _v, ty = Bindlib.unmbind tb in
    val_to_runtime env ctx ty v
  | TVar _, v ->
    (* A type variable being an unresolved type, it can't be deconstructed, so
       we can let it pass through. *)
    Obj.repr v
  | TClosureEnv, v ->
    (* By construction, a closure environment can only be consumed from the same
       scope where it was built (compiled or not) ; for this reason, we can
       safely avoid converting in depth here *)
    Obj.repr v
  | TAbstract _, o -> Obj.repr o
  | _ ->
    Message.error ~internal:true
      "Could not convert value of type %a@ to@ runtime:@ %a" Print.typ ty
      R.Value.format v

and eval_func ctx (env : env) (f : func) args : value * Pos.t =
  let env' =
    List.fold_left2
      (fun env (vm, _) arg ->
        let v_arg, _pos = eval_expr ctx env arg in
        Env.add (Var (Mark.remove vm)) v_arg env)
      env f.func_params args
  in
  try
    let _env = eval_block ctx env' f.func_body in
    Message.error "Function did not finish by a return instruction"
  with
  | Return v -> v
  | Error err -> Message.error "%s" (R.error_to_string err)

and eval_toplevel_func ctx (env : env) (f : func) (arg : value) : value * Pos.t
    =
  assert (List.length f.func_params = 1);
  let env' =
    Env.add (Var (Mark.remove (fst (List.hd f.func_params)))) arg env
  in
  try
    let _env = eval_block ctx env' f.func_body in
    Message.error "Function did not finish by a return instruction"
  with
  | Return v -> v
  | Error err -> Message.error "%s" (R.error_to_string err)

and eval_block ctx (env : env) : block -> env = function
  | [] -> Message.error "Empty block"
  | [(SReturn e, _)] -> raise (Return (eval_expr ctx env e))
  | [(h, _)] -> eval_stmt ctx env h
  | (h, _) :: t -> (
    try
      let env = eval_stmt ctx env h in
      eval_block ctx env t
    with Return (V (Unit, ()), _) -> eval_block ctx env t)

and to_func_value ctx env (f : func) : value =
  let f (args : value list) =
    let env' =
      try
        List.fold_left2
          (fun env (vm, _) arg -> Env.add (Var (Mark.remove vm)) arg env)
          env f.func_params args
      with Invalid_argument _ ->
        Message.error
          "Bad function application - different arity: expected %d parameters, \
           got %d"
          (List.length f.func_params)
          (List.length args)
    in
    try
      let _env = eval_block ctx env' f.func_body in
      Message.error "Function did not finish by a return instruction"
    with
    | Return v -> Mark.remove v
    | Error err -> Message.error "%s" (R.error_to_string err)
  in
  V (Function, f)

and eval_stmt ctx env : stmt -> env = function
  | SInnerFuncDef { name; func } ->
    Env.add (Var (Mark.remove name)) (to_func_value ctx env func) env
  | SLocalInit { name; typ = _; expr } | SLocalDef { name; typ = _; expr } ->
    Env.add (Var (Mark.remove name)) (Mark.remove @@ eval_expr ctx env expr) env
  | SFatalError { pos_expr; error } ->
    let bt = Printexc.get_raw_backtrace () in
    Printexc.raise_with_backtrace
      R.(Error (error, [Expr.pos_to_runtime (Mark.get pos_expr)], None))
      bt
  | SIfThenElse { if_expr; then_block; else_block } ->
    let cond : bool = eval_expr ctx env if_expr |> Mark.remove |> get_bool in
    if cond then eval_block ctx env then_block
    else eval_block ctx env else_block
  | SSwitch { switch_var; switch_var_typ = _; enum_name = _; switch_cases } ->
    let idx, payload_opt =
      lookup_var env (Var switch_var)
      |> function
      | V (Enum { name = _; constr }, e) ->
        let idx, _cstr_s, p_opt = constr e in
        idx, p_opt
      | _ -> assert false
    in
    let { case_block; payload_var_name; _ } = List.nth switch_cases idx in
    let env =
      match payload_opt with
      | None -> env
      | Some p -> Env.add (Var payload_var_name) p env
    in
    eval_block ctx env case_block
  | SReturn expr -> raise (Return (eval_expr ctx env expr))
  | SSpecialOp _ -> .
  | SLocalDecl _ | SBeginTrace _ | SEndTrace _ -> env

and eval_expr (ctx : decl_ctx) (env : env) (e : expr) : value * Pos.t =
  let pos = Mark.get e in
  let e = Mark.remove e in
  match e with
  | EVar v -> lookup_var env (Var v), pos
  | EFunc f -> lookup_var env (Func f), pos
  | EStruct { fields; name } ->
    let fields () =
      let l = StructField.Map.bindings fields in
      List.map
        (fun (sf, e) ->
          StructField.to_string sf, Mark.remove (eval_expr ctx env e))
        l
    in
    let ty = R.Value.Struct { name = StructName.to_string name; fields } in
    V (ty, ()), pos
  | EStructFieldAccess { e1; field; name = _ } ->
    let e1 = eval_expr ctx env e1 in
    begin match Mark.remove e1 with
    | V (Struct { name = _; fields }, x) ->
      let fields = fields x in
      List.assoc (StructField.to_string field) fields, Mark.get e1
    | _ -> Message.error "struct access expr did not evaluate to struct"
    end
  | ETuple el ->
    let el = List.map (fun e -> Mark.remove (eval_expr ctx env e)) el in
    V (Tuple (fun () -> el), ()), pos
  | ETupleAccess { e1; index; _ } ->
    let e1 = eval_expr ctx env e1 in
    begin match Mark.remove e1 with
    | V (Tuple f, x) -> List.nth (f x) index, Mark.get e1
    | _ -> Message.error "unexpected tuple deserialization"
    end
  | EInj { e1; cons; name; expr_typ = _ } ->
    let e1 = eval_expr ctx env e1 in
    let payload_opt =
      match Mark.remove e1 with V (Unit, _) -> None | v -> Some v
    in
    let idx =
      let cstrs = EnumName.Map.find name ctx.ctx_enums in
      EnumConstructor.Map.bindings cstrs
      |> List.find_mapi (fun i (c, _) ->
          if EnumConstructor.equal c cons then Some i else None)
      |> Option.get
    in
    ( V
        ( Enum { name = EnumName.to_string name; constr = Fun.id },
          (idx, EnumConstructor.to_string cons, payload_opt) ),
      Mark.get e1 )
  | EArray { elts; _ } ->
    ( V (Array (fun e -> Mark.remove (eval_expr ctx env e)), Array.of_list elts),
      pos )
  | ELit l -> eval_lit l, pos
  | EPosLit -> V (Position, Expr.pos_to_runtime pos), pos
  | EApp { f; args; _ } ->
    let f = eval_expr ctx env f in
    let args = List.map (fun e -> Mark.remove (eval_expr ctx env e)) args in
    begin match Mark.remove f with
    | V (Function, f) ->
      let x = app_magic f args, pos in
      x
    | _ -> assert false
    end
  | EAppOp { op; args; _ } ->
    let args = List.map (eval_expr ctx env) args in
    eval_op op pos args
  | EExternal { modname; name; ty } ->
    let o =
      R.lookup_value (VarName.to_string (Mark.remove modname), Mark.remove name)
    in
    let o = runtime_to_val ctx env ty o in
    o, pos

and eval_lit (l : lit) : R.Value.t =
  match l with
  | LBool b -> V (Bool, b)
  | LInt i -> V (Integer, i)
  | LRat r -> V (Decimal, r)
  | LMoney m -> V (Money, m)
  | LUnit -> V (Unit, ())
  | LDate d -> V (Date, d)
  | LDuration dur -> V (Duration, dur)

and eval_op ((op, opos) : operator Mark.pos) pos (args : (value * Pos.t) list) :
    value * Pos.t =
  let rpos () = Expr.pos_to_runtime opos in
  let err () =
    Message.error ~internal:true
      ~extra_pos:
        ([
           ( Format.asprintf "Operator (value %a):"
               (Print.operator ~debug:true)
               op,
             opos );
         ]
        @ List.mapi
            (fun i arg ->
              ( Format.asprintf "Argument n°%d, value %a" (i + 1) R.Value.format
                  (Mark.remove arg),
                Mark.get arg ))
            args)
      "Operator %a applied to the wrong@ arguments"
      (Print.operator ~debug:true)
      op
  in
  let open R.Oper in
  let open R.Value in
  Mark.add pos
  @@
  match op, args with
  | Length, [(V (Array _, es), _)] -> V (Integer, Z.of_int (Array.length es))
  | Tag _, [(e', _)] -> e'
  | (FromClosureEnv | ToClosureEnv), [e'] ->
    (* [FromClosureEnv] and [ToClosureEnv] are just there to bypass the need for
       existential types when typing code after closure conversion. There are
       effectively no-ops. *)
    Mark.remove e'
  | (ToClosureEnv | FromClosureEnv), _ -> err ()
  | ArrayAccess n, [(V (Array f, arr), _)] -> f arr.(n)
  | ArrayAccess _, _ -> err ()
  | ConstructorCheck (_, cstr), [(V (Enum { constr; _ }, e), _)] ->
    let cstr_s = EnumConstructor.to_string cstr in
    let _, cstr_s', _ = constr e in
    V (Bool, cstr_s = cstr_s')
  | ConstructorCheck _, _ -> err ()
  | Eq, [e1; e2] ->
    V (Bool, compare (rpos ()) (Mark.remove e1) (Mark.remove e2) = 0)
  | Lt, [e1; e2] ->
    V (Bool, compare (rpos ()) (Mark.remove e1) (Mark.remove e2) < 0)
  | Lte, [e1; e2] ->
    V (Bool, compare (rpos ()) (Mark.remove e1) (Mark.remove e2) <= 0)
  | Gt, [e1; e2] ->
    V (Bool, compare (rpos ()) (Mark.remove e1) (Mark.remove e2) > 0)
  | Gte, [e1; e2] ->
    V (Bool, compare (rpos ()) (Mark.remove e1) (Mark.remove e2) >= 0)
  | Eq, [(V (Position, rpos), _); e1; e2] ->
    V (Bool, compare rpos (Mark.remove e1) (Mark.remove e2) = 0)
  | Lt, [(V (Position, rpos), _); e1; e2] ->
    V (Bool, compare rpos (Mark.remove e1) (Mark.remove e2) < 0)
  | Lte, [(V (Position, rpos), _); e1; e2] ->
    V (Bool, compare rpos (Mark.remove e1) (Mark.remove e2) <= 0)
  | Gt, [(V (Position, rpos), _); e1; e2] ->
    V (Bool, compare rpos (Mark.remove e1) (Mark.remove e2) > 0)
  | Gte, [(V (Position, rpos), _); e1; e2] ->
    V (Bool, compare rpos (Mark.remove e1) (Mark.remove e2) >= 0)
  | Map, [(V (Function, f), _); (V (Array proj, arr), _)] ->
    V (Array Fun.id, Array.map (fun e -> app_magic f [proj e]) arr)
  | ( Map2,
      [
        (V (Position, _), _);
        (V (Function, f), _);
        (V (Array proj1, arr1), _);
        (V (Array proj2, arr2), _);
      ] ) -> (
    try
      V
        ( Array Fun.id,
          Array.map2 (fun e1 e2 -> app_magic f [proj1 e1; proj2 e2]) arr1 arr2
        )
    with Invalid_argument _ ->
      raise R.(Error (NotSameLength, [Expr.pos_to_runtime opos], None)))
  | Reduce, [_; (V (Array _, [||]), _)] -> absent_v
  | Reduce, [(V (Function, f), _); (V (Array proj, arr), _)] ->
    let x0 = proj arr.(0) in
    let xn = Array.sub arr 1 (Array.length arr - 2) in
    let (V (rt, r)) =
      Array.fold_left (fun acc x -> app_magic f [acc; proj x]) x0 xn
    in
    V (R.Optional.rtype rt, Present r)
  | Concat, [(V (Array p1, arr1), _); (V (Array p2, arr2), _)] ->
    V (Array Fun.id, Array.concat [Array.map p1 arr1; Array.map p2 arr2])
  | Filter, [(V (Function, f), _); (V (Array proj, arr), _)] ->
    let arr =
      Array.to_list arr
      |> List.filter_map (fun e ->
          let v = proj e in
          if app_magic f [v] |> get_bool then Some v else None)
      |> Array.of_list
    in
    V (Array Fun.id, arr)
  | Fold, [(V (Function, f), _); (init_v, _); (V (Array proj, arr), _)] ->
    Array.fold_left (fun acc e -> app_magic f [acc; proj e]) init_v arr
  | Find, [_; (V (Array _, [||]), _)] -> absent_v
  | Find, [(V (Function, f), _); (V (Array proj, arr), _)] -> (
    match Array.find_opt (fun e -> app_magic f [proj e] |> get_bool) arr with
    | None ->
      let (V (rt, _)) = proj arr.(0) in
      V (R.Optional.rtype rt, Absent)
    | Some e ->
      let (V (rt, e)) = proj e in
      V (R.Optional.rtype rt, Present e))
  | Sort updown, [(V (Function, f), _); (V (Array proj, arr), _)] ->
    let weighted = Array.map (fun e -> proj e, app_magic f [proj e]) arr in
    let () =
      Array.stable_sort
        (fun (_, w1) (_, w2) ->
          (match updown with `Asc -> 1 | `Desc -> -1)
          * compare (rpos ()) w1 w2)
        weighted
    in
    V (Array Fun.id, Array.map fst weighted)
  | ( Map2,
      [(V (Function, f), _); (V (Array f1, arr1), _); (V (Array f2, arr2), _)] )
    ->
    begin try
      V
        ( Array Fun.id,
          Array.map2 (fun v1 v2 -> app_magic f [f1 v1; f2 v2]) arr1 arr2 )
    with Invalid_argument _ ->
      raise R.(Error (NotSameLength, [Expr.pos_to_runtime opos], None))
    end
  | ( ( Length | Tag _ | Eq | Map | Map2 | Concat | Filter | Fold | Reduce
      | Find | Sort _ ),
      _ ) ->
    err ()
  | Not, [(V (Bool, b), _)] -> V (Bool, o_not b)
  | And, [(V (Bool, b1), _); (V (Bool, b2), _)] -> V (Bool, o_and b1 b2)
  | Or, [(V (Bool, b1), _); (V (Bool, b2), _)] -> V (Bool, o_or b1 b2)
  | Xor, [(V (Bool, b1), _); (V (Bool, b2), _)] -> V (Bool, o_xor b1 b2)
  | (Not | And | Or | Xor), _ -> err ()
  | Minus_int, [(V (Integer, x), _)] -> V (Integer, o_minus_int x)
  | Minus_rat, [(V (Decimal, x), _)] -> V (Decimal, o_minus_rat x)
  | Minus_mon, [(V (Money, x), _)] -> V (Money, o_minus_mon x)
  | Minus_dur, [(V (Duration, x), _)] -> V (Duration, o_minus_dur x)
  | ToInt_rat, [(V (Decimal, x), _)] -> V (Integer, o_toint_rat x)
  | ToInt_mon, [(V (Money, x), _)] -> V (Integer, o_toint_mon x)
  | ToRat_int, [(V (Integer, i), _)] -> V (Decimal, o_torat_int i)
  | ToRat_mon, [(V (Money, i), _)] -> V (Decimal, o_torat_mon i)
  | ToMoney_rat, [(V (Decimal, i), _)] -> V (Money, o_tomoney_rat i)
  | ToMoney_int, [(V (Integer, i), _)] -> V (Money, o_tomoney_int i)
  | Round_mon, [(V (Money, m), _)] -> V (Money, o_round_mon m)
  | Round_rat, [(V (Decimal, m), _)] -> V (Decimal, o_round_rat m)
  | Add_int_int, [(V (Integer, x), _); (V (Integer, y), _)] ->
    V (Integer, o_add_int_int x y)
  | Add_rat_rat, [(V (Decimal, x), _); (V (Decimal, y), _)] ->
    V (Decimal, o_add_rat_rat x y)
  | Add_mon_mon, [(V (Money, x), _); (V (Money, y), _)] ->
    V (Money, o_add_mon_mon x y)
  | ( Add_dat_dur r,
      [(V (Position, _), _); (V (Date, x), _); (V (Duration, y), _)] ) ->
    V (Date, o_add_dat_dur r (rpos ()) x y)
  | Add_dur_dur, [(V (Duration, x), _); (V (Duration, y), _)] ->
    V (Duration, o_add_dur_dur x y)
  | Sub_int_int, [(V (Integer, x), _); (V (Integer, y), _)] ->
    V (Integer, o_sub_int_int x y)
  | Sub_rat_rat, [(V (Decimal, x), _); (V (Decimal, y), _)] ->
    V (Decimal, o_sub_rat_rat x y)
  | Sub_mon_mon, [(V (Money, x), _); (V (Money, y), _)] ->
    V (Money, o_sub_mon_mon x y)
  | Sub_dat_dat, [(V (Date, x), _); (V (Date, y), _)] ->
    V (Duration, o_sub_dat_dat x y)
  | Sub_dat_dur r, [(V (Date, x), _); (V (Duration, y), _)] ->
    V (Date, o_sub_dat_dur r (rpos ()) x y)
  | Sub_dur_dur, [(V (Duration, x), _); (V (Duration, y), _)] ->
    V (Duration, o_sub_dur_dur x y)
  | Mult_int_int, [(V (Integer, x), _); (V (Integer, y), _)] ->
    V (Integer, o_mult_int_int x y)
  | Mult_rat_rat, [(V (Decimal, x), _); (V (Decimal, y), _)] ->
    V (Decimal, o_mult_rat_rat x y)
  | Mult_mon_int, [(V (Money, x), _); (V (Integer, y), _)] ->
    V (Money, o_mult_mon_int x y)
  | Mult_mon_rat, [(V (Money, x), _); (V (Decimal, y), _)] ->
    V (Money, o_mult_mon_rat x y)
  | Mult_dur_int, [(V (Duration, x), _); (V (Integer, y), _)] ->
    V (Duration, o_mult_dur_int x y)
  | ( Div_int_int,
      [(V (Position, div_pos), _); (V (Integer, x), _); (V (Integer, y), _)] )
    ->
    V (Decimal, o_div_int_int div_pos x y)
  | ( Div_rat_rat,
      [(V (Position, div_pos), _); (V (Decimal, x), _); (V (Decimal, y), _)] )
    ->
    V (Decimal, o_div_rat_rat div_pos x y)
  | ( Div_mon_mon,
      [(V (Position, div_pos), _); (V (Money, x), _); (V (Money, y), _)] ) ->
    V (Decimal, o_div_mon_mon div_pos x y)
  | ( Div_mon_int,
      [(V (Position, div_pos), _); (V (Money, x), _); (V (Integer, y), _)] ) ->
    V (Money, o_div_mon_int div_pos x y)
  | ( Div_mon_rat,
      [(V (Position, div_pos), _); (V (Money, x), _); (V (Decimal, y), _)] ) ->
    V (Money, o_div_mon_rat div_pos x y)
  | ( Div_dur_dur,
      [(V (Position, div_pos), _); (V (Duration, x), _); (V (Duration, y), _)] )
    ->
    V (Decimal, o_div_dur_dur div_pos x y)
  | HandleExceptions, [(V (Array proj, exns), _)] -> (
    let exns : _ R.Optional.t array =
      Array.map
        (fun v ->
          match proj v with
          | V (Enum { constr; _ }, v) ->
            begin match constr v with
            | 0, _, _ -> R.Optional.Absent
            | 1, _, Some v ->
              let (V (_rt, v)) = v in
              R.Optional.Present (Obj.magic v)
            | _ -> assert false
            end
          | _ -> assert false)
        exns
    in
    (* Shallow conversion to runtime option, so that we can call
       [handle_exceptions] *)
    match R.handle_exceptions exns with
    | R.Optional.Absent -> absent_v
    | R.Optional.Present (e, rpos) ->
      let tupf = fun () -> [e; V (Position, rpos)] in
      V (R.Optional.rtype (Tuple tupf), R.Optional.Present ()))
  | DebugPrint s, [(v, _)] ->
    Format.fprintf (Message.err_ppf ()) "@{<blue>%s@} = %a@\n" s R.Value.format
      v;
    V (Unit, ())
  | ValueFromJson ((TAbstract tid, _), str), [(V (Unit, ()), _)] ->
    let module E = (val Type.lookup_external tid) in
    V (E.rtype, R.Value.from_json E.rtype (rpos ()) str)
  | ValueFromJson _, _ -> failwith "todo"
  | ( ( Minus_int | Minus_rat | Minus_mon | Minus_dur | ToInt_rat | ToInt_mon
      | ToRat_int | ToRat_mon | ToMoney_rat | ToMoney_int | Round_rat
      | Round_mon | Add_int_int | Add_rat_rat | Add_mon_mon | Add_dat_dur _
      | Add_dur_dur | Sub_int_int | Sub_rat_rat | Sub_mon_mon | Sub_dat_dat
      | Sub_dat_dur _ | Sub_dur_dur | Mult_int_int | Mult_rat_rat | Mult_mon_int
      | Mult_mon_rat | Mult_dur_int | Div_int_int | Div_rat_rat | Div_mon_mon
      | Div_mon_int | Div_mon_rat | Div_dur_dur | Lt | Lte | Gt | Gte
      | HandleExceptions | DebugPrint _ ),
      _ ) ->
    err ()

let interpret_scope (p : Ast.program) (sname : ScopeName.t) (input : value) =
  let ctx = p.ctx.decl_ctx in
  let rec loop env = function
    | [] -> Message.error "%a scope not found" ScopeName.format sname
    | SVar { var; expr; typ = _; _ } :: t ->
      (* Message.debug "adding %a : %a in env" VarName.format_original var *)
      (*   Print.typ typ; *)
      loop (Env.add (Var var) (Mark.remove (eval_expr ctx env expr)) env) t
    | SFunc { var; func; _ } :: t ->
      (* Message.debug "adding func %a in env" FuncName.format_original var; *)
      let env = Env.add (Func var) (to_func_value ctx env func) env in
      loop env t
    | SScope { scope_body_name; scope_body_func; scope_body_var; _ } :: t ->
      if ScopeName.equal scope_body_name sname then
        eval_toplevel_func ctx env scope_body_func input
      else
        let env =
          Env.add (Func scope_body_var)
            (to_func_value ctx env scope_body_func)
            env
        in
        loop env t
  in
  loop Env.empty p.code_items

let empty_scope_input ctx (in_struct_ty : typ) : value =
  match in_struct_ty with
  | TStruct in_sname, pos ->
    let field_tys = StructName.Map.find in_sname ctx.ctx_structs in
    let fields =
      StructField.Map.map
        (function
          | TOption _, _ ->
            (* lcalc and later *)
            let open R.Value in
            V (R.Optional.rtype Unit, R.Optional.Absent)
          | _ ->
            Message.error ~pos
              "Invalid scope for execution or testing: it defines input \
               variables.@ Use@ a@ test@ scope@ that@ calls@ this@ one@ with@ \
               explicit@ inputs,@ or@ the@ @{<cyan>--input@}@ flag@ with@ \
               JSON@ values.")
        field_tys
      |> StructField.Map.bindings
      |> List.map (fun (n, v) -> StructField.to_string n, v)
    in
    V (Struct { name = StructName.to_string in_sname; fields = Fun.id }, fields)
  | _ -> assert false

let rec convert_to_scalc ctx typ value =
  let open R.Value in
  match Mark.remove typ, value with
  | TTuple [typ; (TLit TPos, _)], v ->
    V (Tuple Fun.id, [convert_to_scalc ctx typ v])
  | (TDefault typ | TOption typ), V (Enum enum, v) ->
    begin match enum.constr v with
    | 0, _, _ -> V (R.Optional.rtype Unit, R.Optional.Absent)
    | 1, cstr_s, Some v ->
      let f () = 1, cstr_s, Some (convert_to_scalc ctx typ v) in
      V (Enum { enum with constr = f }, ())
    | _ -> assert false
    end
  | TStruct sname, V (Struct { name; fields }, v) ->
    let fields =
      let struc = StructName.Map.find sname ctx.ctx_structs in
      let struc_fields = StructField.Map.bindings struc in
      let lookup_field sf =
        List.find
          (fun (sf', _) -> StructField.original_string sf' = sf)
          struc_fields
      in
      List.map
        (fun (sf, v) ->
          let sf, typ = lookup_field sf in
          StructField.to_string sf, convert_to_scalc ctx typ v)
        (fields v)
    in
    V (Struct { name; fields = Fun.id }, fields)
  | _, v -> (* TODO ? *) v

let interpret_scope ?input (p : Ast.program) sname =
  let ctx = p.ctx.decl_ctx in
  let in_struct_ty =
    let scope = ScopeName.Map.find sname ctx.ctx_scopes in
    TStruct scope.in_struct_name, Mark.get (ScopeName.get_info sname)
  in
  let input =
    match input with
    | None -> empty_scope_input ctx in_struct_ty
    | Some json ->
      let encoding = Encoding.make_encoding ctx in_struct_ty in
      let v = Encoding.parse_json encoding json in
      convert_to_scalc ctx in_struct_ty v
  in
  interpret_scope p sname input
