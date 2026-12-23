(* This file is part of the Catala compiler, a specification language for tax
   and social benefits computation rules. Copyright (C) 2020-2022 Inria,
   contributor: Denis Merigoux <denis.merigoux@inria.fr>, Alain Delaët-Tixeuil
   <alain.delaet--tixeuil@inria.fr>, Louis Gesbert <louis.gesbert@inria.fr>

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

module ScopeLetList = BoundList.Make (struct
  type 'e elt = 'e scope_let
  type 'e last = 'e constraint 'e = (_ any, _) gexpr

  let subst_elt subst (elt : 'e elt) =
    { elt with scope_let_expr = Expr.stage_subst subst elt.scope_let_expr }

  let subst_last subst e = Expr.stage_subst subst e
end)

module CodeItemList = BoundList.Make (struct
  type 'e elt = 'e code_item
  type 'e last = 'e code_export list

  let subst_elt subst (elt : 'e elt) =
    match elt with
    | ScopeDef (name, scope_body) ->
      let scope_input_var, scope_lets, subst' =
        BoundList.binder_elements scope_body.scope_body_expr
      in
      let scope_body_expr =
        Dirty
          {
            vars = [| scope_input_var |];
            body = scope_lets;
            subst = Var.Subst.merge subst subst';
          }
      in
      ScopeDef (name, { scope_body with scope_body_expr })
    | Topdef (name, ty, vis, e) ->
      Topdef (name, ty, vis, Expr.stage_subst subst e)

  let subst_last subst = List.map (fun (k, e) -> k, Expr.stage_subst subst e)
end)

let map_exprs_in_lets :
    ?typ:(typ -> typ) ->
    f:('expr1 -> 'expr2 boxed) ->
    'expr1 scope_body_expr ->
    'expr2 scope_body_expr box =
 fun ?(typ = Fun.id) ~f scope_body_expr ->
  let f e = Expr.Box.lift (f e) in
  ScopeLetList.map ~last:f
    ~f:(fun v scope_let ->
      ( v,
        BoundList.box_apply
          (fun scope_let_expr ->
            {
              scope_let with
              scope_let_expr;
              scope_let_typ = typ scope_let.scope_let_typ;
            })
          (f scope_let.scope_let_expr) ))
    scope_body_expr

let map_exports ?(kind = fun k -> k) f exports =
  BoundList.box_list
    (List.map
       (fun (k, e) ->
         BoundList.box_apply (fun e -> kind k, e) (Expr.Box.lift (f e)))
       exports)

let map_exprs ?(typ = Fun.id) ~f scopes =
  let fcode v = function
    | ScopeDef (name, body) ->
      let scope_input_var, scope_lets =
        ScopeLetList.unbind body.scope_body_expr
      in
      let new_body_expr = map_exprs_in_lets ~typ ~f scope_lets in
      let new_body_expr = BoundList.bind scope_input_var new_body_expr in
      ( v,
        BoundList.box_apply
          (fun scope_body_expr ->
            ScopeDef (name, { body with scope_body_expr }))
          new_body_expr )
    | Topdef (name, ty, vis, expr) ->
      ( v,
        BoundList.box_apply
          (fun e -> Topdef (name, typ ty, vis, e))
          (Expr.Box.lift (f expr)) )
  in
  let last = map_exports f in
  CodeItemList.map ~f:fcode ~last scopes

let fold_exprs_full ~f ~init scopes =
  let f1 acc def _ =
    match def with
    | Topdef (_, typ, _vis, e) -> f acc e typ
    | ScopeDef (_, scope) ->
      let _, body = ScopeLetList.unbind scope.scope_body_expr in
      let acc, last =
        ScopeLetList.fold_left body ~init:acc ~f:(fun acc sl _ ->
            f acc sl.scope_let_expr sl.scope_let_typ)
      in
      f acc last (TStruct scope.scope_body_output_struct, Expr.pos last)
  in
  CodeItemList.fold_left ~f:f1 ~init scopes

let fold_exprs ~f ~init scopes = fst (fold_exprs_full ~f ~init scopes)

let typ body =
  let pos = Mark.get (StructName.get_info body.scope_body_input_struct) in
  let input_typ = Mark.add pos (TStruct body.scope_body_input_struct) in
  let result_typ = Mark.add pos (TStruct body.scope_body_output_struct) in
  Mark.add pos (TArrow ([input_typ], result_typ))

let get_body_mark scope_body =
  let m0 =
    match ScopeLetList.unbind scope_body.scope_body_expr with
    | _, Last (_, m) | _, Cons ({ scope_let_expr = _, m; _ }, _) -> m
  in
  Expr.with_ty m0 (typ scope_body)

let unfold_body_expr (_ctx : decl_ctx) (scope_let : 'e scope_body_expr) =
  ScopeLetList.fold_right scope_let ~init:Expr.rebox ~f:(fun sl var acc ->
      Expr.make_let_in var sl.scope_let_typ
        (Expr.rebox sl.scope_let_expr)
        acc sl.scope_let_pos)

let input_type ty io =
  match io, ty with
  | (Catala_runtime.Reentrant, iopos), (TArrow (args, ret), tpos) ->
    TArrow (args, (TDefault ret, iopos)), tpos
  | (Catala_runtime.Reentrant, iopos), (ty, tpos) -> TDefault (ty, tpos), iopos
  | _, ty -> ty

let to_expr (ctx : decl_ctx) (body : 'e scope_body) : 'e boxed =
  let var, body_expr = ScopeLetList.unbind body.scope_body_expr in
  let body_expr = unfold_body_expr ctx body_expr in
  let pos = Expr.pos body_expr.e in
  Expr.make_abs [var] body_expr [TStruct body.scope_body_input_struct, pos] pos

let unfold (ctx : decl_ctx) (s : 'e code_item_list) (main_scope : ScopeName.t) :
    'e boxed =
  CodeItemList.fold_lr s ~top:None
    ~down:(fun v item main ->
      match main, item with
      | None, ScopeDef (name, body) when ScopeName.equal name main_scope ->
        Some (Expr.make_var v (get_body_mark body))
      | r, _ -> r)
    ~bottom:(fun _vlist -> function Some v -> v | None -> raise Not_found)
    ~up:(fun var item next ->
      let e, typ =
        match item with
        | ScopeDef (_, body) -> to_expr ctx body, typ body
        | Topdef (_, typ, _vis, expr) -> Expr.rebox expr, typ
      in
      Expr.make_let_in var typ e next (Expr.pos (Expr.unbox e)))

let empty_input_struct_dcalc ctx in_struct_name mark =
  let field_tys = StructName.Map.find in_struct_name ctx.ctx_structs in
  let fields =
    StructField.Map.map
      (function
        | TArrow (ty_in, ty_out), pos ->
          Expr.make_abs
            (List.map (fun _ -> Var.make ~pos "_") ty_in)
            (Expr.box (EEmpty, Expr.with_ty mark ty_out))
            ty_in pos
        | (TDefault _, _) as ty -> Expr.eempty (Expr.with_ty mark ty)
        | _, pos ->
          Message.error ~pos
            "Invalid scope for execution or testing: it defines input \
             variables.@ Use@ a@ test@ scope@ that@ calls@ this@ one@ with@ \
             explicit@ inputs,@ or@ the@ @{<cyan>--input@}@ flag@ with@ JSON@ \
             values.")
      field_tys
  in
  let ty = TStruct in_struct_name, Expr.mark_pos mark in
  Expr.estruct ~name:in_struct_name ~fields (Expr.with_ty mark ty)

let empty_input_struct_lcalc ctx in_struct_name mark =
  let field_tys = StructName.Map.find in_struct_name ctx.ctx_structs in
  let fields =
    StructField.Map.map
      (function
        | TArrow (ty_in, ((TOption _, _) as tret)), pos ->
          (* Context args should return an option *)
          Expr.make_abs
            (List.map (fun _ -> Var.make ~pos "_") ty_in)
            (Expr.einj
               ~e:(Expr.elit LUnit (Expr.with_ty mark (TLit TUnit, pos)))
               ~cons:ConstantNames.none_constr ~name:ConstantNames.option_enum
               (Expr.with_ty mark tret))
            ty_in pos
        | TTuple ((TArrow (ty_in, ((TOption _, _) as tret)), _) :: _), pos ->
          (* ... or a closure if closure conversion is enabled *)
          Expr.make_tuple
            [
              Expr.make_abs
                (List.map (fun _ -> Var.make ~pos:Pos.void "_") ty_in)
                (Expr.einj
                   ~e:(Expr.elit LUnit (Expr.with_ty mark (TLit TUnit, pos)))
                   ~cons:ConstantNames.none_constr
                   ~name:ConstantNames.option_enum (Expr.with_ty mark tret))
                ty_in pos;
              Expr.eappop
                ~op:(Operator.ToClosureEnv, pos)
                ~args:[Expr.etuple [] (Expr.with_ty mark (TTuple [], pos))]
                ~tys:[TTuple [], pos]
                (Expr.with_ty mark (TClosureEnv, pos));
            ]
            mark
        | (TOption _, pos) as ty ->
          (* lcalc and later *)
          Expr.einj ~cons:ConstantNames.none_constr
            ~name:ConstantNames.option_enum
            ~e:(Expr.elit LUnit (Expr.with_ty mark (TLit TUnit, pos)))
            (Expr.with_ty mark ty)
        | _, pos ->
          Message.error ~pos
            "Invalid scope for execution or testing: it defines input \
             variables.@ Use@ a@ test@ scope@ that@ calls@ this@ one@ with@ \
             explicit@ inputs,@ or@ the@ @{<cyan>--input@}@ flag@ with@ JSON@ \
             values.")
      field_tys
  in
  let ty = TStruct in_struct_name, Expr.mark_pos mark in
  Expr.estruct ~name:in_struct_name ~fields (Expr.with_ty mark ty)

let free_vars_body_expr scope_lets =
  ScopeLetList.fold_right scope_lets ~init:Expr.free_vars ~f:(fun sl v acc ->
      Var.Set.union (Var.Set.remove v acc) (Expr.free_vars sl.scope_let_expr))

let free_vars_item = function
  | ScopeDef (_, { scope_body_expr; _ }) ->
    let v, body = ScopeLetList.unbind scope_body_expr in
    Var.Set.remove v (free_vars_body_expr body)
  | Topdef (_, _, _, expr) -> Expr.free_vars expr

let free_vars scopes =
  CodeItemList.fold_right scopes
    ~init:(fun _vlist -> Var.Set.empty)
    ~f:(fun item v acc ->
      Var.Set.union (Var.Set.remove v acc) (free_vars_item item))

let get_mark_witness body =
  let _, be = ScopeLetList.unbind body.scope_body_expr in
  match be with
  | Last e -> Some (Mark.get e)
  | bl -> (
    try
      Some
        (ScopeLetList.find bl ~f:(fun sl -> Some (Mark.get sl.scope_let_expr)))
    with Not_found -> None)
