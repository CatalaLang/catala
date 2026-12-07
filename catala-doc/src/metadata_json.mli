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

(** Structured JSON metadata export ([catala-doc-metadata.json]) for post-build
    hooks and external scripts. *)

type doc_meta = {
  src_path : string;
  slug : string;
  lang : I18n.lang;
  module_name : string option;
  status : Doc_ir.status_badge option;
  usages : Doc_ir.usage list;
  backlinks : string list;
}
(** Document-level metadata exported to [catala-doc-metadata.json]. *)

type page_entry = { page : Target.page_info; doc : doc_meta option }

val entry_of_page :
  page:Target.page_info -> Doc_ir.document option -> page_entry
(** Builds a {!page_entry} from a {!Target.page_info} and optional parsed IR. *)

val jstr : string -> string
(** Encodes an OCaml string as a JSON string literal. *)

val write :
  target:string ->
  src_dir:string ->
  out_dir:Catala_utils.File.t ->
  pages:page_entry list ->
  string
(** Writes [catala-doc-metadata.json] and returns its relative filename
    (["catala-doc-metadata.json"]). *)
