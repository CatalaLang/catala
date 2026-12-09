(* This file is part of catala-doc, a multi-target documentation generator for
   Catala projects. Copyright (C) 2026 Inria, contributors: Gautier Raimondi
   <gautier.raimondi@cnaf.fr>

   Licensed under the Apache License, Version 2.0 (the "License"); you may not
   use this file except in compliance with the License. You may obtain a copy of
   the License at

   http://www.apache.org/licenses/LICENSE-2.0

   Unless required by applicable law or agreed to in writing, software
   distributed under the License is distributed on an "AS IS" BASIS, WITHOUT
   WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied. See the
   License for the specific language governing permissions and limitations under
   the License. *)

(** Type-safe binary cache serialization and atomic-friendly file helpers for
    staged Ninja builds.

    Raw polymorphic [Marshal] is intentionally hidden behind {!Make}, which
    stamps every file with the OCaml runtime version, executable digest, and a
    per-type schema tag. *)

val ensure_dir_safe : string -> unit
(** Recursively creates [dir] and its parents, ignoring [EEXIST] races from
    parallel Ninja workers. Could be patched in Catala_utils's [ensure_dir] *)

val runtime_stamp : unit -> string
(** Returns a stable fingerprint of the OCaml runtime version and current
    executable binary, used to invalidate stale caches on upgrades. *)

val write_string_if_changed : string -> string -> unit
(** Writes [content] to [path] only when [path] does not exist or differs,
    preserving Ninja [restat] mtimes. *)

module Make (S : sig
  type t

  val tag : string
end) : sig
  val write : string -> S.t -> unit
  val write_if_changed : string -> S.t -> unit
  val read : string -> S.t
end
