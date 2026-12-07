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

(** Shared Markdown helpers reused across Markdown-family dialects. *)

val escape_title_attr : string -> string
(** Replaces ['"'] with [&quot;] for safe insertion inside double-quoted
    Markdown image/link title attributes. *)

val encode_md_dest : string -> string
(** Encodes spaces ([' '] -> ["%20"]) in Markdown link/image destinations. *)

val render_code_span : string -> string
(** Wraps [s] in the shortest CommonMark-valid backtick delimiter longer than
    any backtick run inside [s]. *)

val frontmatter_title : string -> string

val shields_badge :
  color:string option ->
  key:string ->
  label:string ->
  kind:I18n.status_kind ->
  string

val render_relative_link :
  current_slug:string ->
  target:Doc_ir.link_target ->
  alias:string option ->
  is_embed:bool ->
  string

val render_relative_image :
  current_slug:string ->
  target_slug:string ->
  alt:string ->
  title:string option ->
  is_icon:bool ->
  string

val quote_lines : string -> string
val html_abbr : term:string -> definition:string -> is_code:bool -> string

val footer :
  ctx:Target.context ->
  source_prefix:string ->
  backlinks_block:
    (cfg:I18n.t -> lang:I18n.lang -> Doc_ir.backlink list -> string) ->
  backlinks:Doc_ir.backlink list ->
  rel_src_path:string ->
  git_info:Index.git_info option ->
  string

val linked_backlinks_block :
  render_link:
    (current_slug:string ->
    target:Doc_ir.link_target ->
    alias:string option ->
    is_embed:bool ->
    string) ->
  render_details:(open_:bool -> summary:string -> body:string -> string) ->
  current_slug:string ->
  cfg:I18n.t ->
  lang:I18n.lang ->
  Doc_ir.backlink list ->
  string

module type DIALECT = sig
  val render_title : string -> string

  val render_badge :
    color:string option ->
    key:string ->
    label:string ->
    kind:I18n.status_kind ->
    string

  val render_link :
    current_slug:string ->
    target:Doc_ir.link_target ->
    alias:string option ->
    is_embed:bool ->
    string

  val render_image :
    current_slug:string ->
    target_slug:string ->
    alt:string ->
    title:string option ->
    is_icon:bool ->
    string

  val render_toc : unit -> string

  val render_admonition :
    icons:string Catala_utils.String.Map.t ->
    kind:Doc_ir.admonition_kind ->
    adm_type:string ->
    title:string ->
    body:string ->
    string

  val render_details : open_:bool -> summary:string -> body:string -> string
  val render_abbr : term:string -> definition:string -> is_code:bool -> string

  val render_footer :
    ctx:Target.context ->
    current_slug:string ->
    backlinks:Doc_ir.backlink list ->
    rel_src_path:string ->
    git_info:Index.git_info option ->
    string

  val finalize :
    out_dir:Catala_utils.File.t -> pages:Target.page_info list -> string list
end

module Make (_ : DIALECT) : Target.BACKEND
