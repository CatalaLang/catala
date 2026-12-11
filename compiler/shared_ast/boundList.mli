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

(** Bound lists are non-empty linked lists where each element is a binder onto
    the next. They are useful for ordered program definitions, like nested
    let-ins.

    [let a = e1 in e2] is thus represented as [Cons (e1, {a. Last e2})].

    The following provides a few utility functions for their traversal and
    manipulation. In particular, [map] functions take care of unbinding, then
    properly rebinding the variables. *)

open Definitions

type ('elt, 'last) t = ('elt, 'last) bound_list =
  | Last of 'last
  | Cons of 'elt * ('elt, 'last) t binder

val binder_elements : 'a binder -> var * 'a * Var.Subst.t

val box_apply : ('a -> 'b) -> 'a box -> 'b box

val box_apply2 : ('a -> 'b -> 'c) -> 'a box -> 'b box -> 'c box

val box_list : 'a box list -> 'a list box

val bind : var -> 'elt box -> 'elt binder box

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

module Make (X: Arg):
  S with type 'e elt = 'e X.elt
     and type 'e last = 'e X.last
