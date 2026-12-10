(* This file is part of the Catala compiler, a specification language for tax
   and social benefits computation rules. Copyright (C) 2020-2022 Inria,
   contributor: Louis Gesbert <louis.gesbert@inria.fr>

   Licensed under the Apache License, Version 2.0 (the "License"); you may not
   use this file except in compliance with the License. You may obtain a copy of
   the License at

   http://www.apache.org/licenses/LICENSE-2.0

   Unless required by applicable law or agreed to in writing, software
   distributed under the License is distributed on an "AS IS" BASIS, WITHOUT
   WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied. See the
   License for the specific language governing permissions and limitations under
   the License. *)

open Definitions

type ('elt, 'last) t = ('elt, 'last) bound_list =
  | Last of 'last
  | Cons of 'elt * ('elt, 'last) t binder

let binder_elements = function
  | Bind { vars = [|v|]; body } -> v, body, Var.Subst.empty
  | Dirty { vars = [|v|]; body; subst } -> v, body, subst
  | _ -> invalid_arg "BoundList.binder_elements: binder with arity != 1 found"

let box_apply f box = { e = f box.e; free_vars = box.free_vars }

let box_apply2 f box1 box2 = { e = f box1.e box2.e; free_vars = Var.Set.union box1.free_vars box2.free_vars }

let box_list bl =
  List.fold_left (fun acc box -> { e = box.e :: acc.e; free_vars = Var.Set.union acc.free_vars box.free_vars }) { e = []; free_vars = Var.Set.empty } (List.rev bl)

let bind var box = {
  e = Bind { vars = [|var|]; body = box.e };
  free_vars = Var.Set.remove var box.free_vars;
}

module type Arg = sig
  type 'e elt
    constraint 'e = ('a any, _) gexpr
  type 'e last
    constraint 'e = ('a any, _) gexpr
  val subst_elt: Var.Subst.t -> 'e elt -> 'e elt
  val subst_last: Var.Subst.t -> 'e last -> 'e last
end

module type S = sig

  type 'e elt
    constraint 'e = ('a any, _) gexpr
  type 'e last
    constraint 'e = ('a any, _) gexpr
  type 'e t = ('e elt, 'e last) bound_list

  val cons :
    var ->
    'e elt box ->
    'e t box ->
    'e t box

  val unbind: 'e t binder -> var * 'e t

  val to_seq : 'e t -> (var * 'e elt) Seq.t
  (** Note that the boundlist terminator is ignored in the resulting sequence *)

  val of_list :
    (var * 'e elt box) list ->
    last:'e last box ->
    'e t box

  val last : 'e t -> 'e last
  val iter : f:(var -> 'e elt -> unit) -> 'e t -> 'e last
  val find : f:('e elt -> 'a option) -> 'e t -> 'a

  val fold_left :
    f:('acc -> 'e elt -> var -> 'acc) ->
    init:'acc ->
    'e t ->
    'acc * 'e last

  val fold_right :
    f:('e elt -> var -> 'acc -> 'acc) ->
    init:('e last -> 'acc) ->
    'e t ->
    'acc

  val fold_lr :
    top:'dacc ->
    down:(var -> 'e elt -> 'dacc -> 'dacc) ->
    bottom:('e last -> 'dacc -> 'uacc) ->
    up:(var -> 'e elt -> 'uacc -> 'uacc) ->
    'e t ->
    'uacc
  (** Bi-directional fold: [down] accumulates downwards, starting from [top]; upon
      reaching [last], [bottom] is called; then [up] accumulates on the way back
      up *)

  val map :
    f:(var -> 'e1 elt -> var * 'e2 elt box) ->
    last:('e1 last -> 'e2 last box) ->
    'e1 t ->
    'e2 t box

  val map_last :
    f:(var -> 'e1 elt -> var * 'e2 elt box) ->
    last:('e1 last -> 'e2 t box) ->
    'e1 t ->
    'e2 t box
  (** A more expressive version of [map] that allows extending the tail (e.g. to
      append new elements) *)

  val fold_map :
    f:('ctx -> var -> 'e1 elt -> 'ctx * var * 'e2 elt box) ->
    last:('ctx -> 'e1 last -> 'ret * 'e2 last box) ->
    init:'ctx ->
    'e1 t ->
    'ret * 'e2 t box

  val equal :
    f:('e elt -> 'e elt -> bool) ->
    last:('e last -> 'e last -> bool) ->
    ('e t as 'l) ->
    'l ->
    bool

  val compare :
    f:('e elt -> 'e elt -> int) ->
    last:('e last -> 'e last -> int) ->
    ('e t as 'l) ->
    'l ->
    int

  val stage_subst : Var.Subst.t -> 'e t -> 'e t
end

module Make(X: Arg) :
  S with type 'e elt = 'e X.elt
     and type 'e last = 'e X.last
= struct

  type 'e elt = 'e X.elt
  type 'e last = 'e X.last
  type 'e t = ('e elt, 'e last) bound_list

  let stage_subst subst = function
    | Last l -> Last (X.subst_last subst l)
    | Cons (item, next_bind) ->
      let item = X.subst_elt subst item in
      let v, body, subst1 = binder_elements next_bind in
      Cons (item, Dirty { vars = [|v|]; body; subst = Var.Subst.merge subst subst1 })

  let unbind binder =
    let v, body, subst = binder_elements binder in
    let subst, v = Var.refresh subst v in
    v, stage_subst subst body

  let cons var item list =
    let binder = bind var list in
    {
      e = Cons (item.e, binder.e);
      free_vars = Var.Set.union binder.free_vars item.free_vars;
    }

  let rec of_list list ~last =
    match list with
    | [] -> box_apply (fun l -> Last l) last
    | (var, item) :: list -> cons var item (of_list list ~last)

  let rec to_seq = function
    | Last _ -> Seq.empty
    | Cons (item, next_bind) ->
      fun () ->
        let v, next = unbind next_bind in
        Seq.Cons ((v, item), to_seq next)

  let rec last = function
    | Last e -> e
    | Cons (_, bnd) ->
      let _, next = unbind bnd in
      last next

  let rec iter ~f = function
    | Last l -> l
    | Cons (item, next_bind) ->
      let var, next = unbind next_bind in
      f var item;
      iter ~f next

  let rec find ~f = function
    | Last _ -> raise Not_found
    | Cons (item, next_bind) -> (
        match f item with
        | Some r -> r
        | None ->
          let _, next = unbind next_bind in
          find ~f next)

  let rec fold_left ~f ~init = function
    | Last l -> init, l
    | Cons (item, next_bind) ->
      let var, next = unbind next_bind in
      fold_left ~f ~init:(f init item var) next

  let rec fold_right ~f ~init = function
    | Last l -> init l
    | Cons (item, next_bind) ->
      let var_next, next = unbind next_bind in
      let result_next = fold_right ~f ~init next in
      f item var_next result_next

  let rec fold_lr ~top ~down ~bottom ~up = function
    | Last l -> bottom l top
    | Cons (item, next_bind) ->
      let var, next = unbind next_bind in
      let top = down var item top in
      let bottom = fold_lr ~down ~up ~top ~bottom next in
      up var item bottom

  let rec map_last ~f ~last = function
    | Last l -> last l
    | Cons (item, next_bind) ->
      let var, next = unbind next_bind in
      let var, item = f var item in
      cons var item (map_last ~f ~last next)

  let map ~f ~last =
    map_last ~f ~last:(fun l -> box_apply (fun l -> Last l) (last l))

  let rec fold_map ~f ~last ~init:ctx = function
    | Last l ->
      let ret, l = last ctx l in
      ret, box_apply (fun l -> Last l) l
    | Cons (item, next_bind) ->
      let var, next = unbind next_bind in
      let ctx, var, item = f ctx var item in
      let ctx, next = fold_map ~f ~last ~init:ctx next in
      ctx, cons var item next

  let rec equal ~f ~last a b =
    match a, b with
    | Last l1, Last l2 -> last l1 l2
    | Cons (item1, next_bind1), Cons (item2, next_bind2) ->
      f item1 item2
      &&
      let v1, body1, subst1 = binder_elements next_bind1 in
      let v2, body2, subst2 = binder_elements next_bind2 in
      let v1', v2' = Var.unify v1 v2 in
      equal ~f ~last
        (stage_subst (Var.Subst.add subst1 v1 v1') body1)
        (stage_subst (Var.Subst.add subst2 v2 v2') body2)
    | _ -> false

  let rec compare ~f ~last a b =
    match a, b with
    | Last l1, Last l2 -> last l1 l2
    | Cons (item1, next_bind1), Cons (item2, next_bind2) -> (
        match f item1 item2 with
        | 0 ->
          let v1, body1, subst1 = binder_elements next_bind1 in
          let v2, body2, subst2 = binder_elements next_bind2 in
          let v1', v2' = Var.unify v1 v2 in
          compare ~f ~last
            (stage_subst (Var.Subst.add subst1 v1 v1') body1)
            (stage_subst (Var.Subst.add subst2 v2 v2') body2)
        | n -> n)
    | Last _, Cons _ -> -1
    | Cons _, Last _ -> 1
end
