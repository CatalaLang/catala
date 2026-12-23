(* This file is part of the Catala compiler, a specification language for tax
   and social benefits computation rules. Copyright (C) 2024 Inria, contributor:
   Louis Gesbert <louis.gesbert@inria.fr>

   Licensed under the Apache License, Version 2.0 (the "License"); you may not
   use this file except in compliance with the License. You may obtain a copy of
   the License at

   http://www.apache.org/licenses/LICENSE-2.0

   Unless required by applicable law or agreed to in writing, software
   distributed under the License is distributed on an "AS IS" BASIS, WITHOUT
   WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied. See the
   License for the specific language governing permissions and limitations under
   the License. *)

open Catala_utils
open Definitions

module DefaultBindlibCtxRename : Bindlib.Renaming = struct
  (* This code is a copy-paste from Bindlib, they forgot to expose the default
     implementation ! *)
  type ctxt = int String.Map.t

  let empty_ctxt = String.Map.empty

  let split_name : string -> string * int =
   fun name ->
    let len = String.length name in
    (* [i] is the index of the first first character of the suffix. *)
    let i =
      let is_digit c = '0' <= c && c <= '9' in
      let first_digit = ref len in
      let first_non_0 = ref len in
      while !first_digit > 0 && is_digit name.[!first_digit - 1] do
        decr first_digit;
        if name.[!first_digit] <> '0' then first_non_0 := !first_digit
      done;
      !first_non_0
    in
    if
      i = len || not (i >= 2 && name.[i - 1] = '_' && name.[i - 2] = '_')
      (* The || clause is a Catala addition *)
    then name, 0
    else String.sub name 0 (i - 2), int_of_string (String.sub name i (len - i))

  let get_suffix : string -> int -> ctxt -> int * ctxt =
   fun name suffix ctxt ->
    let n = try String.Map.find name ctxt with String.Map.Not_found _ -> -1 in
    let suffix = if suffix > n then suffix else n + 1 in
    suffix, String.Map.add name suffix ctxt

  let merge_name : string -> int -> string =
   fun prefix suffix ->
    if suffix > 0 then
      prefix ^ "__" ^ string_of_int suffix (* The "__" is a Catala addition *)
    else prefix

  let new_name : string -> ctxt -> string * ctxt =
   fun name ctxt ->
    let prefix, suffix = split_name name in
    let suffix, ctxt = get_suffix prefix suffix ctxt in
    merge_name prefix suffix, ctxt

  let reserve_name : string -> ctxt -> ctxt =
   fun name ctxt ->
    let prefix, suffix = split_name name in
    try
      let n = String.Map.find prefix ctxt in
      if suffix <= n then ctxt else String.Map.add prefix suffix ctxt
    with String.Map.Not_found _ -> String.Map.add prefix suffix ctxt

  let reset_context_for_closed_terms = false
  let skip_constant_binders = false
  let constant_binder_name = None
end

module type BindlibCtxt = module type of Bindlib.Ctxt (DefaultBindlibCtxRename)

type config = {
  reserved : string list;
  sanitize_varname : string -> string;
  skip_constant_binders : bool;
  constant_binder_name : string option;
}

type context = {
  config : config;
  bindCtx : (module BindlibCtxt);
  bcontext : DefaultBindlibCtxRename.ctxt;
  reserved : Var.Names.t;
  vars : string -> string;
  scopes : ScopeName.t -> ScopeName.t;
  topdefs : TopdefName.t -> TopdefName.t;
  structs : StructName.t -> StructName.t;
  fields : StructField.t -> StructField.t;
  enums : EnumName.t -> EnumName.t;
  constrs : EnumConstructor.t -> EnumConstructor.t;
  abstract_types : AbstractType.t -> AbstractType.t;
}

let default_config =
  {
    reserved = [];
    sanitize_varname = Fun.id;
    skip_constant_binders = false;
    constant_binder_name = None;
  }

let unbind_gen stage_subst ctx b =
  let vars, body, subst = Expr.binder_elements b in
  let subst, vars1 =
    Array.fold_left_map
      (fun subst v ->
        Var.refresh_with_rename subst (Var.rename v (ctx.vars (Var.name v))))
      (Var.Subst.reserve_names subst ctx.reserved)
      vars
  in
  ( vars1,
    stage_subst subst body,
    { ctx with reserved = Var.Subst.reserved_names subst } )

let unmbind_in ctx b = unbind_gen Expr.stage_subst ctx b

let unbind_in_scope ctx b =
  match unbind_gen Scope.ScopeLetList.stage_subst ctx b with
  | [| var |], body, ctx -> var, body, ctx
  | _ -> assert false

let unbind_in_program ctx b =
  match unbind_gen Scope.CodeItemList.stage_subst ctx b with
  | [| var |], body, ctx -> var, body, ctx
  | _ -> assert false

let set_rewriters
    ?scopes
    ?topdefs
    ?structs
    ?fields
    ?enums
    ?constrs
    ?abstract_types
    ctx =
  (fun ?(scopes = ctx.scopes)
    ?(topdefs = ctx.topdefs)
    ?(structs = ctx.structs)
    ?(fields = ctx.fields)
    ?(enums = ctx.enums)
    ?(constrs = ctx.constrs)
    ?(abstract_types = ctx.abstract_types)
    ()
  ->
    {
      ctx with
      scopes;
      topdefs;
      structs;
      fields;
      enums;
      constrs;
      abstract_types;
    })
    ?scopes ?topdefs ?structs ?fields ?enums ?constrs ?abstract_types ()

let new_id ctx name =
  let module BindCtx = (val ctx.bindCtx) in
  let reserved, name = Var.Names.refresh ctx.reserved name in
  let bcontext = DefaultBindlibCtxRename.reserve_name name ctx.bcontext in
  name, { ctx with bcontext; reserved }

let new_var_id ctx name = new_id ctx (ctx.vars name)

let reserve_name ctx name =
  {
    ctx with
    bcontext = DefaultBindlibCtxRename.reserve_name name ctx.bcontext;
    reserved = Var.Names.reserve ctx.reserved name;
  }

let get_ctx config =
  let module BindCtx = Bindlib.Ctxt (struct
    include DefaultBindlibCtxRename

    let skip_constant_binders = config.skip_constant_binders
    let constant_binder_name = config.constant_binder_name
  end) in
  {
    config;
    bindCtx = (module BindCtx);
    bcontext =
      List.fold_left
        (fun ctx name -> DefaultBindlibCtxRename.reserve_name name ctx)
        BindCtx.empty_ctxt config.reserved;
    reserved = List.fold_left Var.Names.reserve Var.Names.empty config.reserved;
    vars = config.sanitize_varname;
    scopes = Fun.id;
    topdefs = Fun.id;
    structs = Fun.id;
    fields = Fun.id;
    enums = Fun.id;
    constrs = Fun.id;
    abstract_types = Fun.id;
  }

let typ ctx ty =
  let rec aux = function
    | TStruct n, m -> Bindlib.box (TStruct (ctx.structs n), m)
    | TEnum n, m -> Bindlib.box (TEnum (ctx.enums n), m)
    | TAbstract n, m -> Bindlib.box (TAbstract (ctx.abstract_types n), m)
    | ty -> Type.map aux ty
  in
  Bindlib.unbox (aux ty)

(* {2 Handling expressions} *)

let rec expr : type k.
    context -> (k, 'm) gexpr -> Var.Names.t * (k, 'm) gexpr boxed =
 fun ctx e ->
  let fm m = Expr.map_ty (typ ctx) m in
  match e with
  | EExternal { name = External_scope s, pos }, m ->
    ( ctx.reserved,
      Expr.eexternal ~name:(External_scope (ctx.scopes s), pos) (fm m) )
  | EExternal { name = External_value d, pos }, m ->
    ( ctx.reserved,
      Expr.eexternal ~name:(External_value (ctx.topdefs d), pos) (fm m) )
  | EAbs { binder; tys }, m ->
    let vars, body, ctx = unmbind_in ctx binder in
    let reserved, body = expr ctx body in
    let _reserved, vars =
      Array.fold_left_map
        (fun reserved v ->
          let is_constant = not (Var.Set.mem v body.free_vars) in
          match ctx.config.constant_binder_name with
          | Some underscore when is_constant ->
            ( Var.Names.free reserved (Var.name v),
              Var.make ~pos:(Var.pos v) underscore )
          | _ -> reserved, v)
        reserved vars
    in
    let binder = Expr.bind vars body in
    ctx.reserved, Expr.eabs binder (List.map (typ ctx) tys) (fm m)
  | EApp { f = EAbs { binder; tys = tyabs }, mabs; args; tys = tyapp }, mapp ->
    (* let-in: forward the context to not reuse the name being defined *)
    let vars, body, ctx = unmbind_in ctx binder in
    let reserved, body = expr ctx body in
    let reserved, vars =
      (* - handle unused variables specific renaming rules
         - otherwise reserve the var name within arguments *)
      let reserved, vars =
        Array.fold_left_map
          (fun reserved v ->
            let is_constant = not (Var.Set.mem v body.free_vars) in
            match ctx.config.constant_binder_name with
            | Some underscore when is_constant ->
              ( Var.Names.free reserved (Var.name v),
                Var.make ~pos:(Var.pos v) underscore )
            | _ ->
              if is_constant && ctx.config.skip_constant_binders then
                Var.Names.free reserved (Var.name v), v
              else Var.Names.reserve reserved (Var.name v), v)
          reserved vars
      in
      reserved, vars
    in
    let binder = Expr.bind vars body in
    let f = Expr.eabs binder (List.map (typ ctx) tyabs) (fm mabs) in
    let reserved, args =
      List.fold_left_map
        (fun reserved a -> expr { ctx with reserved } a)
        reserved args
    in
    reserved, Expr.eapp ~f ~args ~tys:(List.map (typ ctx) tyapp) (fm mapp)
  | EStruct { name; fields }, m ->
    let reserved, fields =
      StructField.Map.fold
        (fun fld e (reserved, map) ->
          let reserved, e = expr { ctx with reserved } e in
          reserved, StructField.Map.add (ctx.fields fld) e map)
        fields
        (ctx.reserved, StructField.Map.empty)
    in
    reserved, Expr.estruct ~name:(ctx.structs name) ~fields (fm m)
  | EStructAccess { name; field; e }, m ->
    let reserved, e = expr ctx e in
    ( reserved,
      Expr.estructaccess ~name:(ctx.structs name) ~field:(ctx.fields field) ~e
        (fm m) )
  | EInj { name; e; cons }, m ->
    let reserved, e = expr ctx e in
    ( reserved,
      Expr.einj ~name:(ctx.enums name) ~cons:(ctx.constrs cons) ~e (fm m) )
  | EMatch { name; e; cases }, m ->
    let reserved, e = expr ctx e in
    let cases =
      (* Name reuse is allowed across branches *)
      EnumConstructor.Map.fold
        (fun cons e map ->
          let _reserved, e = expr { ctx with reserved } e in
          EnumConstructor.Map.add (ctx.constrs cons) e map)
        cases EnumConstructor.Map.empty
    in
    reserved, Expr.ematch ~name:(ctx.enums name) ~cases ~e (fm m)
  | EIfThenElse { cond; etrue; efalse }, m ->
    let reserved, cond = expr ctx cond in
    let _, etrue = expr { ctx with reserved } etrue in
    let _, efalse = expr { ctx with reserved } efalse in
    reserved, Expr.eifthenelse cond etrue efalse (fm m)
  | e ->
    Expr.map_gather ~typ:(typ ctx) ~acc:ctx.reserved ~join:Var.Names.merge
      ~f:(expr ctx) e

let scope_name ctx s = ctx.scopes s
let topdef_name ctx s = ctx.topdefs s
let struct_name ctx s = ctx.structs s
let enum_name ctx e = ctx.enums e
let abstract_type ctx t = ctx.abstract_types t

(* {2 Handling scopes} *)

(** Maps carrying around a naming context, enriched at each [unbind] *)
let rec boundlist_map_ctx ~f ~last ~ctx = function
  | Last l ->
    let ctx, last_elt = last ctx l in
    ctx, BoundList.box_apply (fun l -> Last l) last_elt
  | Cons (item, next_bind) ->
    let var, next, ctx = unbind_in_scope ctx next_bind in
    let ctx, next = boundlist_map_ctx ~f ~last ~ctx next in
    let ctx, var =
      (* The renaming of [var] handled by the unbind ensures consistency within
         its body (next_bind) ; here we want, in addition, to make sure it
         doesn't conflict with another name within the item itself.

         Note: with the 'constant_binder' flags, an unused var won't affect
         renaming within the item itself, but it might still have affected
         renaming within [next_bind], which was already computed. *)
      let is_constant = not (Var.Set.mem var next.free_vars) in
      let reserved, var =
        match ctx.config.constant_binder_name with
        | Some underscore when is_constant ->
          Var.Names.empty, Var.make ~pos:(Var.pos var) underscore
        | _ ->
          if is_constant && ctx.config.skip_constant_binders then
            Var.Names.empty, var
          else Var.Names.reserve Var.Names.empty (Var.name var), var
      in
      { ctx with reserved }, var
    in
    let ctx, item = f ctx item in
    let next_bind = BoundList.bind var next in
    ( ctx,
      BoundList.box_apply2
        (fun item next_bind -> Cons (item, next_bind))
        item next_bind )

let rename_vars_in_lets ctx scope_body_expr =
  boundlist_map_ctx scope_body_expr ~ctx
    ~last:(fun ctx e ->
      let reserved, e = expr ctx e in
      { ctx with reserved }, e)
    ~f:(fun ctx scope_let ->
      let reserved, e = expr ctx scope_let.scope_let_expr in
      ( { ctx with reserved },
        BoundList.box_apply
          (fun scope_let_expr ->
            {
              scope_let with
              scope_let_expr;
              scope_let_typ = typ ctx scope_let.scope_let_typ;
            })
          (Expr.Box.lift e) ))

let code_items ctx fty (items : 'e code_item_list) =
  let rec aux ctx = function
    | Last exports ->
      ( BoundList.box_apply
          (fun e -> Last e)
          (Scope.map_exports
             ~kind:(function
               | KScope s -> KScope (scope_name ctx s)
               | KTopdef d -> KTopdef (topdef_name ctx d)
               | KTest s -> KTest (scope_name ctx s))
             (fun e -> snd (expr ctx e))
             exports),
        ctx )
    | Cons (ScopeDef (name, body), next_bind) ->
      let scope_input_var, scope_lets, ctx1 =
        unbind_in_scope ctx body.scope_body_expr
      in
      let scope_body =
        let _ctx, scope_lets = rename_vars_in_lets ctx1 scope_lets in
        let scope_input_var =
          let is_constant =
            not (Var.Set.mem scope_input_var scope_lets.free_vars)
          in
          match ctx.config.constant_binder_name with
          | Some underscore when is_constant ->
            Var.make ~pos:(Var.pos scope_input_var) underscore
          | _ -> scope_input_var
        in
        let scope_body_expr = BoundList.bind scope_input_var scope_lets in
        BoundList.box_apply
          (fun scope_body_expr ->
            {
              scope_body_input_struct =
                struct_name ctx body.scope_body_input_struct;
              scope_body_output_struct =
                struct_name ctx body.scope_body_output_struct;
              scope_body_expr;
              scope_body_visibility = body.scope_body_visibility;
            })
          scope_body_expr
      in
      let scope_var, next, ctx =
        match body.scope_body_visibility with
        | Public ->
          (* The scope name is already registered in the bcontext *)
          let name, pos = ScopeName.get_info (scope_name ctx name) in
          let v = Var.make ~pos name in
          let v0, body, subst = BoundList.binder_elements next_bind in
          let next =
            Scope.CodeItemList.stage_subst (Var.Subst.add subst v0 v) body
          in
          v, next, ctx
        | Private ->
          (* Otherwise, it is treated as a normal variable *)
          unbind_in_program ctx next_bind
      in
      let next_body, ctx = aux ctx next in
      let next_bind = BoundList.bind scope_var next_body in
      ( BoundList.box_apply2
          (fun body next_bind -> Cons (ScopeDef (name, body), next_bind))
          scope_body next_bind,
        ctx )
    | Cons (Topdef (name, ty, visibility, e), next_bind) ->
      let topdef_var, next, ctx =
        match visibility with
        | Public ->
          (* The topef name is already registered in the bcontext *)
          let name, pos = TopdefName.get_info (topdef_name ctx name) in
          let v = Var.make name ~pos in
          let v0, body, subst = BoundList.binder_elements next_bind in
          let next =
            Scope.CodeItemList.stage_subst (Var.Subst.add subst v0 v) body
          in
          v, next, ctx
        | Private ->
          (* Otherwise, it is treated as a normal variable *)
          unbind_in_program ctx next_bind
      in
      let _subst, e = expr ctx e in
      let ty = fty ty in
      let next_body, ctx = aux ctx next in
      let next_bind = BoundList.bind topdef_var next_body in
      ( BoundList.box_apply2
          (fun e next_bind ->
            Cons (Topdef (name, ty, visibility, e), next_bind))
          (Expr.Box.lift e) next_bind,
        ctx )
  in
  (* let items = Scope.CodeItemList.stage_subst {ctx.reserved items in *)
  let items, ctx = aux ctx items in
  items.e, ctx

module PathMap = Map.Make (Uid.Path)

(* Intermediate structure used by function [Renaming.program] *)
type type_renaming_ctx = {
  path_ctx : context PathMap.t;
  toplevel_module : ModuleName.t option;
  prefix_module : bool;
  modnames_conflict : bool;
  structs_map : StructName.t StructName.Map.t;
  fields_map : StructField.t StructField.Map.t;
  enums_map : EnumName.t EnumName.Map.t;
  abstract_type_map : AbstractType.t AbstractType.Map.t;
  constrs_map : EnumConstructor.t EnumConstructor.Map.t;
  ctx_structs : struct_ctx;
  ctx_enums : enum_ctx;
  namespaced_fields : bool;
  namespaced_constrs : bool;
  f_struct : string -> string;
  f_field : string -> string;
  f_enum : string -> string;
  f_constr : string -> string;
  f_abstract_type : string -> string;
}

let add_module_prefix ctx path str =
  let pfx =
    match List.rev path, ctx.toplevel_module with
    | [], None -> []
    | [], Some md | md :: _, _ -> [ModuleName.to_string md]
  in
  String.concat "." (pfx @ [str])

let get_path_ctx decl_ctx tctx ctx0 path =
  try tctx.path_ctx, PathMap.find path tctx.path_ctx
  with PathMap.Not_found _ ->
    let ctx =
      if tctx.modnames_conflict then
        let rec get_used_modules modtree path =
          match path with
          | [] ->
            Option.to_list tctx.toplevel_module @ ModuleName.Map.keys modtree
          | [m] -> m :: ModuleName.Map.keys (ModuleName.Map.find m modtree).deps
          | m :: path ->
            get_used_modules (ModuleName.Map.find m modtree).deps path
        in
        List.fold_left
          (fun ctx mname -> reserve_name ctx (ModuleName.to_string mname))
          ctx0
          (get_used_modules decl_ctx.ctx_modules path)
      else ctx0
    in
    PathMap.add path ctx tctx.path_ctx, ctx

let process_path (p : Uid.Path.t) = List.map ModuleName.normalise p

let process_type_ident
    (decl_ctx : decl_ctx)
    ctx0
    type_ident
    (tctx : type_renaming_ctx) =
  match type_ident with
  | TypeIdent.Struct name ->
    let fields = StructName.Map.find name decl_ctx.ctx_structs in
    let path = process_path (StructName.path name) in
    let add_prefix =
      if
        tctx.prefix_module
        && TypeIdent.Set.mem (Struct name) decl_ctx.ctx_public_types
      then add_module_prefix tctx path
      else Fun.id
    in
    let path_ctx, ctx = get_path_ctx decl_ctx tctx ctx0 path in
    let str, pos = StructName.get_info name in
    let str = add_prefix str in
    let id, ctx = new_id ctx (tctx.f_struct str) in
    let new_name = StructName.fresh ~from:name path (id, pos) in
    let ctx1, fields_map, ctx_fields =
      StructField.Map.fold
        (fun name ty (ctx, fields_map, ctx_fields) ->
          let str, pos = StructField.get_info name in
          let str = add_prefix str in
          let id, ctx = new_id ctx (tctx.f_field str) in
          let new_name = StructField.fresh ~from:name (id, pos) in
          ( ctx,
            StructField.Map.add name new_name fields_map,
            StructField.Map.add new_name ty ctx_fields ))
        fields
        ( (if tctx.namespaced_fields then ctx0 else ctx),
          tctx.fields_map,
          StructField.Map.empty )
    in
    let ctx = if tctx.namespaced_fields then ctx else ctx1 in
    {
      tctx with
      path_ctx = PathMap.add path ctx path_ctx;
      structs_map = StructName.Map.add name new_name tctx.structs_map;
      fields_map;
      ctx_structs = StructName.Map.add new_name ctx_fields tctx.ctx_structs;
    }
  | TypeIdent.Enum name when EnumName.equal name ConstantNames.option_enum ->
    (* The option type shouldn't be renamed, it has special handling in
       backends. FIXME: could the fact that it's special be detected differently
       from id comparison ? Structure maybe, or a more specific construct ? *)
    let constrs = EnumName.Map.find name decl_ctx.ctx_enums in
    let ctx = PathMap.find [] tctx.path_ctx in
    let ctx1, constrs_map =
      EnumConstructor.Map.fold
        (fun name _ (ctx, constrs_map) ->
          let str, _ = EnumConstructor.get_info name in
          let ctx = reserve_name ctx str in
          ctx, EnumConstructor.Map.add name name constrs_map)
        constrs
        ((if tctx.namespaced_constrs then ctx0 else ctx), tctx.constrs_map)
    in
    let ctx = if tctx.namespaced_constrs then ctx else ctx1 in
    {
      tctx with
      path_ctx = PathMap.add [] ctx tctx.path_ctx;
      enums_map = EnumName.Map.add name name tctx.enums_map;
      constrs_map;
      ctx_enums = EnumName.Map.add name Expr.option_enum_config tctx.ctx_enums;
    }
  | TypeIdent.Enum ename ->
    let constrs = EnumName.Map.find ename decl_ctx.ctx_enums in
    let path = process_path (EnumName.path ename) in
    let add_prefix =
      if
        tctx.prefix_module
        && TypeIdent.Set.mem (Enum ename) decl_ctx.ctx_public_types
      then add_module_prefix tctx path
      else Fun.id
    in
    let str, pos = EnumName.get_info ename in
    let str = add_prefix str in
    let path_ctx, ctx = get_path_ctx decl_ctx tctx ctx0 path in
    let id, ctx = new_id ctx (tctx.f_enum str) in
    let new_name = EnumName.fresh ~from:ename path (id, pos) in
    let ctx1, constrs_map, ctx_constrs =
      EnumConstructor.Map.fold
        (fun name ty (ctx, constrs_map, ctx_constrs) ->
          let str, pos = EnumConstructor.get_info name in
          let str =
            if tctx.namespaced_constrs then str
            else EnumName.base ename ^ "." ^ str
          in
          let str = add_prefix str in
          let id, ctx = new_id ctx (tctx.f_constr str) in
          let new_name = EnumConstructor.fresh ~from:name (id, pos) in
          ( ctx,
            EnumConstructor.Map.add name new_name constrs_map,
            EnumConstructor.Map.add new_name ty ctx_constrs ))
        constrs
        ( (if tctx.namespaced_constrs then ctx0 else ctx),
          tctx.constrs_map,
          EnumConstructor.Map.empty )
    in
    let ctx = if tctx.namespaced_constrs then ctx else ctx1 in
    {
      tctx with
      path_ctx = PathMap.add path ctx path_ctx;
      enums_map = EnumName.Map.add ename new_name tctx.enums_map;
      constrs_map;
      ctx_enums = EnumName.Map.add new_name ctx_constrs tctx.ctx_enums;
    }
  | TypeIdent.Abstract tname ->
    let path = process_path (AbstractType.path tname) in
    let add_prefix =
      if
        tctx.prefix_module
        && TypeIdent.Set.mem (Abstract tname) decl_ctx.ctx_public_types
      then add_module_prefix tctx path
      else Fun.id
    in
    let str, pos = AbstractType.get_info tname in
    let str = add_prefix str in
    let path_ctx, ctx = get_path_ctx decl_ctx tctx ctx0 path in
    let id, ctx = new_id ctx (tctx.f_abstract_type str) in
    let new_name = AbstractType.fresh ~from:tname path (id, pos) in
    {
      tctx with
      path_ctx = PathMap.add path ctx path_ctx;
      abstract_type_map =
        AbstractType.Map.add tname new_name tctx.abstract_type_map;
    }

let cap s = String.to_id s |> String.capitalize_ascii
let uncap s = String.to_id s |> String.uncapitalize_ascii

(* Todo? - handle separate namespaces ? (e.g. allow a field and var to have the
   same name for backends that support it) *)
let program
    ~reserved
    ~skip_constant_binders
    ~constant_binder_name
    ~namespaced_fields
    ~namespaced_constrs
    ~prefix_module
    ~modnames_conflict
    ?forced_module_name
    ?(f_var = String.to_snake_case)
    ?(f_struct = cap)
    ?(f_field = uncap)
    ?(f_enum = cap)
    ?(f_constr = cap)
    ?(f_abstract_type = cap)
    p =
  let cfg =
    {
      reserved;
      sanitize_varname = f_var;
      skip_constant_binders;
      constant_binder_name;
    }
  in
  let p =
    (* Java requires a class name: we use its filename which is almost
       equivalent to its module name (if any). If there are no module
       name, we enforce it here. It allows to reserve the name to
       avoid clashes with local name declarations. *)
    match forced_module_name with
    | None -> p
    | Some name ->
      let module_name =
        Some
          ( ModuleName.fresh (name, Pos.void),
            match p.module_name with
            | None ->
              { hash = Hash.raw name; is_stdlib = false; is_external = false }
            | Some (_, itf_id) -> itf_id )
      in
      { p with module_name }
  in
  let ctx = get_ctx cfg in
  (* Each module needs its separate ctx since resolution is qualified ; and name
     resolution in a given module must be processed consistently independently
     on the current context. *)
  let type_renaming_ctx =
    {
      path_ctx = PathMap.empty;
      toplevel_module = Option.map fst p.module_name;
      prefix_module;
      modnames_conflict;
      structs_map = StructName.Map.empty;
      fields_map = StructField.Map.empty;
      enums_map = EnumName.Map.empty;
      abstract_type_map = AbstractType.Map.empty;
      constrs_map = EnumConstructor.Map.empty;
      ctx_structs = StructName.Map.empty;
      ctx_enums = EnumName.Map.empty;
      namespaced_fields;
      namespaced_constrs;
      f_struct;
      f_field;
      f_enum;
      f_constr;
      f_abstract_type;
    }
  in
  let type_renaming_ctx =
    {
      type_renaming_ctx with
      path_ctx = fst (get_path_ctx p.decl_ctx type_renaming_ctx ctx []);
    }
  in
  let type_renaming_ctx =
    (* We first run the renaming on public idents alone, to be sure it is not
       affected by private definitions *)
    TypeIdent.Set.fold
      (process_type_ident p.decl_ctx ctx)
      p.decl_ctx.ctx_public_types type_renaming_ctx
    (* Warning: the folding order matters here, if a module contains e.g. two
       fields with the same name. This fold relies on UIDs, and is thus
       dependent on the definition order. Another possibility would be to fold
       lexicographically, but the result would be "less intuitive" *)
  in
  let path_ctx = type_renaming_ctx.path_ctx in
  let path_ctx, scopes_map =
    ScopeName.Map.fold
      (fun name info (path_ctx, scopes_map) ->
        let path = process_path (ScopeName.path name) in
        if info.visibility = Private then
          (* Private scopes / topdefs in the root module will be renamed through
             the variables binding them in the code_items. It's important that
             they don't affect the renaming of public items *)
          path_ctx, scopes_map
        else
          (* Public items need to be renamed deterministically ; in particular,
             when coming from other modules, they are referred to through their
             uids *)
          let str, pos = ScopeName.get_info name in
          let str =
            if prefix_module then add_module_prefix type_renaming_ctx path str
            else str
          in
          let path_ctx, ctx =
            try path_ctx, PathMap.find path path_ctx
            with PathMap.Not_found _ -> PathMap.add path ctx path_ctx, ctx
          in
          let id, ctx = new_id ctx (f_var str) in
          let new_name = ScopeName.fresh ~from:name path (id, pos) in
          ( PathMap.add path ctx path_ctx,
            ScopeName.Map.add name new_name scopes_map ))
      p.decl_ctx.ctx_scopes
      (path_ctx, ScopeName.Map.empty)
  in
  let path_ctx, topdefs_map, ctx_topdefs =
    TopdefName.Map.fold
      (fun name (typ, visibility) (path_ctx, topdefs_map, ctx_topdefs) ->
        let path = process_path (TopdefName.path name) in
        if visibility = Private then
          (* Private scopes / topdefs in the root module will be renamed through
             the variables binding them in the code_items. *)
          ( path_ctx,
            topdefs_map,
            TopdefName.Map.add name (typ, visibility) ctx_topdefs )
          (* [typ] is rewritten later on *)
        else
          let str, pos = TopdefName.get_info name in
          let str =
            if prefix_module then add_module_prefix type_renaming_ctx path str
            else str
          in
          let path_ctx, ctx =
            try path_ctx, PathMap.find path path_ctx
            with PathMap.Not_found _ -> PathMap.add path ctx path_ctx, ctx
          in
          let id, ctx = new_id ctx (f_var str) in
          let new_name = TopdefName.fresh ~from:name path (id, pos) in
          ( PathMap.add path ctx path_ctx,
            TopdefName.Map.add name new_name topdefs_map,
            TopdefName.Map.add new_name (typ, visibility) ctx_topdefs ))
      p.decl_ctx.ctx_topdefs
      (path_ctx, TopdefName.Map.empty, TopdefName.Map.empty)
  in
  (* At this point, all public idents have been deterministically mapped. We
     proceed with the remaining typedefs *)
  let type_renaming_ctx =
    let remaining_type_ids =
      TypeIdent.Set.diff
        (StructName.Map.fold
           (fun s _ -> TypeIdent.Set.add (Struct s))
           p.decl_ctx.ctx_structs
        @@ EnumName.Map.fold
             (fun e _ -> TypeIdent.Set.add (Enum e))
             p.decl_ctx.ctx_enums TypeIdent.Set.empty)
        p.decl_ctx.ctx_public_types
    in
    TypeIdent.Set.fold
      (process_type_ident p.decl_ctx ctx)
      remaining_type_ids
      { type_renaming_ctx with path_ctx }
  in
  (* And update the scope infos; the types in the topdefs are taken care of by
     the generic rewrite of [decl_ctx] *)
  let ctx_scopes =
    ScopeName.Map.fold
      (fun name info ctx_scopes ->
        let name =
          try ScopeName.Map.find name scopes_map
          with ScopeName.Map.Not_found _ -> name
        in
        let info =
          {
            in_struct_name =
              StructName.Map.find info.in_struct_name
                type_renaming_ctx.structs_map;
            out_struct_name =
              StructName.Map.find info.out_struct_name
                type_renaming_ctx.structs_map;
            out_struct_fields =
              ScopeVar.Map.map
                (fun fld ->
                  StructField.Map.find fld type_renaming_ctx.fields_map)
                info.out_struct_fields;
            visibility = info.visibility;
          }
        in
        ScopeName.Map.add name info ctx_scopes)
      p.decl_ctx.ctx_scopes ScopeName.Map.empty
  in
  (* Note: another possibility would be to process the scope info along with the
     renamings, but in a first pass for public items, and a second for private
     ones. This would fail if e.g. a public scope depends on a private struct,
     which could actually be a feature. *)
  let ctx = PathMap.find [] path_ctx in
  let ctx =
    set_rewriters ctx
      ~scopes:(fun n ->
        Option.value ~default:n @@ ScopeName.Map.find_opt n scopes_map)
      ~topdefs:(fun n ->
        Option.value ~default:n @@ TopdefName.Map.find_opt n topdefs_map)
      ~structs:(fun n -> StructName.Map.find n type_renaming_ctx.structs_map)
      ~fields:(fun n -> StructField.Map.find n type_renaming_ctx.fields_map)
      ~enums:(fun n -> EnumName.Map.find n type_renaming_ctx.enums_map)
      ~constrs:(fun n ->
        EnumConstructor.Map.find n type_renaming_ctx.constrs_map)
      ~abstract_types:(fun n ->
        AbstractType.Map.find n type_renaming_ctx.abstract_type_map)
  in
  let ctx_public_types =
    TypeIdent.Set.map
      (function
        | Struct s ->
          Struct (StructName.Map.find s type_renaming_ctx.structs_map)
        | Enum s -> Enum (EnumName.Map.find s type_renaming_ctx.enums_map)
        | Abstract s ->
          Abstract (AbstractType.Map.find s type_renaming_ctx.abstract_type_map))
      p.decl_ctx.ctx_public_types
  in
  let ctx_abstract_types =
    AbstractType.Map.fold
      (fun _ -> AbstractType.Set.add)
      type_renaming_ctx.abstract_type_map AbstractType.Set.empty
  in
  let decl_ctx =
    {
      p.decl_ctx with
      ctx_enums = type_renaming_ctx.ctx_enums;
      ctx_structs = type_renaming_ctx.ctx_structs;
      ctx_abstract_types;
      ctx_scopes;
      ctx_topdefs;
      ctx_public_types;
    }
  in
  let decl_ctx = Program.map_decl_ctx ~f:(typ ctx) decl_ctx in
  let code_items, _ctx = code_items ctx (typ ctx) p.code_items in
  { p with decl_ctx; code_items }, ctx

(* This first-class module wrapping is here to allow a polymorphic renaming
   function to be passed around *)

module type Renaming = sig
  val apply : 'e program -> 'e program * context
end

type t = (module Renaming)

let apply (module R : Renaming) = R.apply

let program
    ~reserved
    ~skip_constant_binders
    ~constant_binder_name
    ~namespaced_fields
    ~namespaced_constrs
    ~prefix_module
    ~modnames_conflict
    ?forced_module_name
    ?f_var
    ?f_struct
    ?f_field
    ?f_enum
    ?f_constr
    ?f_abstract_type
    () =
  let module M = struct
    let apply p =
      program ~reserved ~skip_constant_binders ~constant_binder_name
        ~namespaced_fields ~namespaced_constrs ~prefix_module ~modnames_conflict
        ?forced_module_name ?f_var ?f_struct ?f_field ?f_enum ?f_constr
        ?f_abstract_type p
  end in
  (module M : Renaming)

let default =
  program () ~reserved:default_config.reserved
    ~skip_constant_binders:default_config.skip_constant_binders
    ~constant_binder_name:default_config.constant_binder_name
    ~f_var:String.to_snake_case ~f_struct:Fun.id ~f_field:Fun.id ~f_enum:Fun.id
    ~f_constr:Fun.id ~f_abstract_type:Fun.id ~namespaced_fields:true
    ~namespaced_constrs:true ~prefix_module:false ~modnames_conflict:false
