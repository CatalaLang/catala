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

(** Ninja build-file generator for parallel documentation builds. *)

val generate :
  cfg:Config.t ->
  catala_doc_exe:string ->
  config_args:string list ->
  cache_dir:string ->
  batch_size:int ->
  Format.formatter ->
  unit
(** Emits a Ninja build file orchestrating Stages 0–3 ({!Stages.run_index},
    {!Stages.run_parse}, {!Stages.run_merge}, {!Stages.run_emit}) and static
    asset copies. *)
