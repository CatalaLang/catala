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

(** Backend interface ({!BACKEND}) and target-agnostic helpers shared across all
    documentation emitters (Markdown dialects and standalone HTML5). *)

type page_info = {
  rel_path : string;  (** Output path relative to [out_dir]. *)
  label : string;  (** Base stem label. *)
  title : string;  (** Display title (frontmatter/module title or [label]). *)
  headings : string list;  (** All heading titles extracted from the page. *)
  excerpt : string;
      (** Short plain-text preview (up to 180 chars) for search. *)
}
(** Per-page metadata collected during Stage 3 (Emit) and passed to
    {!BACKEND.finalize}. *)

type context = {
  repo : Config.repo option;
      (** Optional repository settings used to build source-file links in
          footers. *)
  lang : I18n.lang;  (** Default (or per-document) language. *)
  i18n : I18n.t;  (** User-configured [[i18n]] and [[status]] overrides. *)
  custom_css : string option;
      (** Optional custom CSS appended in HTML output. *)
  admonition_icons : string Catala_utils.String.Map.t;
      (** Casefolded [adm_type -> icon] overrides from [[admonition_icons]]. *)
}

(** Output backend signature implemented by every built-in target. *)
module type BACKEND = sig
  val file_ext : string
  (** Output file extension including the leading dot (e.g. [".md"], [".html"]).
  *)

  val emit : ctx:context -> Doc_ir.document -> string
  (** Renders a single {!Doc_ir.document} to its target output string. *)

  val finalize :
    ctx:context ->
    out_dir:Catala_utils.File.t ->
    pages:page_info list ->
    string list
  (** Runs once after all pages are emitted to write site-wide files (e.g.
      [SUMMARY.md], [index.html], [search-index.js]). Returns the relative paths
      (inside [out_dir]) of all generated files so [--clean] tracks them in
      [.catala-doc-manifest]. *)
end

(** {2 Shared target-agnostic backend helpers} *)

val escape_html : string -> string
(** Escapes [&], [<], [>], ['"'], and ['\''] for safe HTML text and attribute
    output. *)

val source_blob_url : ctx:context -> rel_src_path:string -> string option
(** Builds a browseable source-file URL from [ctx.repo]. Infers GitHub
    ([/blob/]) vs GitLab ([/-/blob/]) when [blob_template] is [None]. *)

val is_external_url : string -> bool
(** [true] for external URL schemes ([http://], [https://], [mailto:], [ftp:],
    [file:]). *)

val is_anchor : string -> bool
(** [true] for same-page fragment anchors ([#...]). *)

val relative_path : from_slug:string -> to_slug:string -> string
(** Computes a POSIX relative path from [from_slug]'s parent directory to
    [to_slug]. External URLs and bare anchors ([#...]) are returned unchanged.
*)
