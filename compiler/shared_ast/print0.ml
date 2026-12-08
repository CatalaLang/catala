(* This file is part of the Catala compiler, a specification language for tax
   and social benefits computation rules. Copyright (C) 2026 Inria,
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

module type Arg = sig
  val expr : ?debug:bool -> unit -> Format.formatter -> ('a, 'm) gexpr -> unit
  val typ : Format.formatter -> typ -> unit
  val operator : ?debug:bool -> Format.formatter -> 'a operator -> unit
end

let p_ref = ref None
let register_printers p = p_ref := Some p
let p = lazy (Option.get !p_ref)

let expr ?debug x =
  let (lazy (module P : Arg)) = p in
  P.expr ?debug x

let typ x =
  let (lazy (module P : Arg)) = p in
  P.typ x

let operator ?debug x =
  let (lazy (module P : Arg)) = p in
  P.operator ?debug x
