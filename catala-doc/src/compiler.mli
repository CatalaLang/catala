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

(** Source classification and per-file lowering into {!Doc_ir.document}. *)

type source_kind = Catala | Markdown | Asset

val classify_file : Catala_utils.File.t -> source_kind
(** Classifies a source path as a Catala file, a Markdown file, or a static
    asset. *)

val parse_to_ir :
  options:Transform.options ->
  index:Index.t ->
  on_broken_link:(Index.broken_link -> unit) ->
  src_dir:string ->
  current_slug:string ->
  strict:bool ->
  ?ignore_tests:bool ->
  Catala_utils.File.t ->
  Doc_ir.document option
(** Parses a single source file into a {!Doc_ir.document}. Returns [None] for
    assets or empty documents. When [strict] is [false], Catala parse errors
    fall back to raw Markdown with a warning. *)
