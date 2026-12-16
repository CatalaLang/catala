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

open Catala_utils

module type Arg = sig
  val style : Ocolor_types.style
end

module Make (Arg : Arg) () = struct
  let fresh_id =
    let count = ref 0 in
    fun () ->
      let n = !count in
      incr count;
      n

  module M = struct
    type t = { id : int; name : string; pos : Pos.t }

    let compare x y = Int.compare x.id y.id
    let equal x y = Int.equal x.id y.id
    let hash x = x.id

    let format ppf x =
      Format.pp_open_stag ppf (Ocolor_format.Ocolor_style_tag Arg.style);
      Format.pp_print_string ppf x.name;
      (* Format.pp_print_int ppf t.id; (* uncomment for precise uid debug *) *)
      Format.pp_close_stag ppf ()
  end

  include M
  module Set = Set.Make (M)
  module Map = Map.Make (M)

  let make ?(pos = Pos.void) name = { id = fresh_id (); name; pos }
  let name x = x.name
  let id x = x.id
  let pos x = x.pos
  let fresh ?(name = "_") ?(pos = Pos.void) () = { id = fresh_id (); name; pos }
  let dup x = { x with id = fresh_id () }
  let rename x name = { x with name }

  let unify v1 v2 =
    let id = fresh_id () in
    { v1 with id }, { v2 with id }

  let split_name =
    let re =
      Re.(
        compile
          (whole_string
             (seq
                [
                  group (non_greedy (rep any));
                  opt (seq [str "__"; group (rep1 digit)]);
                ])))
    in
    fun name ->
      let gr = Re.exec re name in
      ( Re.Group.get gr 1,
        match Re.Group.get_opt gr 2 with
        | None -> 0
        | Some nb -> int_of_string nb )

  let join_name base i = if i = 0 then base else base ^ "__" ^ string_of_int i

  type var = t

  module Subst = struct
    type t = { subst : var Map.t; rev : var Map.t; names : int String.Map.t }

    let empty = { subst = Map.empty; rev = Map.empty; names = String.Map.empty }

    let single x y =
      let base, i = split_name y.name in
      {
        subst = Map.singleton x y;
        rev = Map.singleton y x;
        names = String.Map.singleton base i;
      }

    let refresh_suffix subst name =
      let base, i = split_name name in
      match String.Map.find_opt base subst.names with
      | None -> base, i
      | Some n -> base, max i (n + 1)

    let reserve_name t name =
      let base, i = split_name name in
      { t with
        names =
          String.Map.update base
            (function None -> Some i | Some j -> Some (max i j))
            t.names }

    let add ({ subst; rev; names } as t) x y =
      if equal x y then { subst; rev; names }
      else
        let t = reserve_name t y.name in
        match Map.find_opt x rev with
        | None -> { t with subst = Map.add x y subst; rev = Map.add y x rev }
        | Some x0 ->
          (* we already have x0->x and add x->y: replace with x0->y instead *)
          {
            t with
            subst = Map.add x0 y subst;
            rev = Map.add y x0 (Map.remove x rev);
          }

    let merge subst1 subst2 =
      {
        subst =
          Map.union
            (fun _ v1 v2 ->
               if equal v1 v2 then Some v1 else
                 Message.error ~internal:true "Variable substitution error")
            subst1.subst subst2.subst;
        rev = Map.union (fun _ x _ -> Some x) subst1.rev subst2.rev;
        names =
          String.Map.union
            (fun _ i1 i2 -> Some (max i1 i2))
            subst1.names subst2.names;
      }

    let apply { subst; _ } x =
      match Map.find_opt x subst with Some y -> y | None -> x

    let check_capture { subst; _ } set =
      let keys = Map.fold (fun k _ -> Set.add k) subst Set.empty in
      assert (Set.disjoint keys set)

    let add_fresh_var t ?pos name =
      let base, i = refresh_suffix t name in
      { t with
        names =
          String.Map.update base
            (function None -> Some i | Some j -> Some (max i j))
            t.names },
      make ?pos (join_name base i)
  end

  let refresh subst x =
    let base, i = Subst.refresh_suffix subst x.name in
    let y = { x with id = fresh_id (); name = join_name base i } in
    Subst.add subst x y, y
end
