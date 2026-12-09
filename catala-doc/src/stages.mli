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

(** Staged documentation pipeline workers and on-disk stage caches: [index] ->
    [parse] -> [merge] -> [emit] -> [finalize]. Orchestrated by {!Ninja}. *)

val run_index : cfg:Config.t -> out_path:string -> unit
(** Stage 0 (Index): walks sources, loads glossary and Git metadata, writes
    [index.bin]. *)

val run_parse : cfg:Config.t -> index_path:string -> batch_file:string -> unit
(** Stage 1 (Parse): parses a batch of source files into per-file [.ir] and
    [.meta] cache files. *)

val run_merge : meta_list_file:string -> out_path:string -> unit
(** Stage 2 (Merge): merges per-file module bindings, backlink edges, and
    diagnostics into [globals.bin]. *)

val check_strict_diagnostics : cache_dir:string -> unit
(** Reads [globals.bin] from [cache_dir] and raises an error if any broken links
    are present. Used to abort before emission in [--strict] mode. *)

val run_emit : cfg:Config.t -> globals_path:string -> batch_file:string -> unit
(** Stage 3 (Emit): emits target output files and [.pageinfo] records for a
    batch of [.ir] files. *)

val run_finalize : cfg:Config.t -> cache_dir:string -> unit
(** Stage 4 (Finalize): finalizes site artifacts, runs hooks, cleans stale
    files, and reports diagnostics. *)

val write_plan :
  cache_dir:string ->
  pageinfo_files:string list ->
  asset_rel_paths:string list ->
  unit
(** Writes [plan.bin] into [cache_dir] for Stage 4 ({!run_finalize}). *)

val pageinfo_has_output : string -> bool
(** Returns [true] if [pi_path] exists and represents a non-skipped emitted
    page. *)
