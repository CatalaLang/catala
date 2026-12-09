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

(** Shared documentation build pipeline, manifest cleanup, diagnostics, and
    in-process single-threaded runner ([catala-doc build]). *)

open Catala_utils

type doc_meta = {
  detected_lang : I18n.lang option;
  page_title : (string * string) option;
  module_binding : (string * string) option;
  usage_links : (string * string * string option) list;
  outgoing_links : (string * string) list;
  broken_links : Index.broken_link list;
}
(** Per-file Stage 1 metadata collected for cross-file Stage 2 merging. *)

type merged_globals = {
  detected_lang : I18n.lang option;
  modules : (string * string) list;
  backlinks : (string * Doc_ir.backlink list) list;
  broken_links : Index.broken_link list;
}
(** Project-wide Stage 2 symbols, backlinks, and diagnostics. *)

val check_src_dir : File.t -> unit
(** Errors out if [src_dir] does not exist or is not a directory. *)

val compute_ignored : Config.t -> string list * string list

val make_transform_options :
  ?detected_lang:I18n.lang -> Config.t -> Transform.options

val make_context : ?detected_lang:I18n.lang -> Config.t -> Target.context
val out_path : out_dir:File.t -> rel_dir:string -> string -> File.t

val check_dest_unique :
  string String.Map.t -> src:File.t -> dest:File.t -> string String.Map.t
(** Records [dest -> src] in the ownership map, or raises a collision error if
    another source already maps to [dest]. *)

val make_broken_link_collector :
  unit -> (Index.broken_link -> unit) * (unit -> Index.broken_link list)
(** Returns [(add, get)] for collection of {!Index.broken_link} diagnostics. *)

val compute_slug : src_root:File.t -> File.t -> string

val resolve_doc_usages :
  modules:string String.Map.t -> Doc_ir.document -> Doc_ir.document
(** Resolves each {!Doc_ir.usage}'s [target_slug] against the project-wide
    declared module map ([> Module M -> slug]), falling back to the
    filename-based resolution computed during Stage 1. *)

val meta_of_doc :
  detected_lang:I18n.lang option ->
  label:string ->
  broken_links:Index.broken_link list ->
  Doc_ir.document option ->
  doc_meta
(** Extracts Stage 1 {!doc_meta} from a parsed document (or empty metadata if
    skipped). *)

val merge_metas : doc_meta list -> merged_globals
(** Stage 2 merge: combines per-file {!doc_meta} into sorted module bindings,
    resolved backlinks, and deduplicated broken-link diagnostics. *)

val apply_globals :
  modules:string String.Map.t ->
  backlinks:Doc_ir.backlink list String.Map.t ->
  Doc_ir.document ->
  Doc_ir.document
(** Attaches resolved module usages and backlinks from Stage 2 onto [doc]. *)

val extract_page_info :
  rel_path:string -> label:string -> Doc_ir.document option -> Target.page_info

val emit_doc :
  backend:(module Target.BACKEND) ->
  ctx:Target.context ->
  out_dir:File.t ->
  dest:File.t ->
  label:string ->
  Doc_ir.document ->
  Metadata_json.page_entry
(** Emits a single document to [dest] and returns its metadata entry. *)

val report_diagnostics :
  strict:bool ->
  ambiguous:(string * string * string) list ->
  broken_links:Index.broken_link list ->
  unit
(** Logs ambiguous page names at debug level and reports broken links as a
    warning, or raises an error when [strict] is [true]. *)

val finalize :
  cfg:Config.t ->
  backend:(module Target.BACKEND) ->
  ctx:Target.context ->
  out_dir:File.t ->
  current_files:String.Set.t ->
  generated_pages:Target.page_info list ->
  metadata_entries:Metadata_json.page_entry list ->
  doc_count:int ->
  asset_count:int ->
  ambiguous:(string * string * string) list ->
  broken_links:Index.broken_link list ->
  unit
(** Finalizes backend site artifacts, writes [catala-doc-metadata.json] if
    enabled, cleans stale entries when [--clean] is set, runs post-build hooks,
    prints the summary, and reports diagnostics. *)

val run : Config.t -> unit
(** Executes Stages 0–4 in-process. *)
