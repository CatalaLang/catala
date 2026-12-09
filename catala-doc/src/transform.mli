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

(** Target-independent frontends that lower raw Markdown or {!Catala_bridge} AST
    output into a typed {!Doc_ir.document}.

    Handles YAML frontmatter, status badges, module imports, admonitions, inline
    links/images/tooltips/abbreviations, and glossary tables. *)

type options = {
  default_lang : I18n.lang;  (** Default language for plain [.md] files. *)
  i18n : I18n.t;  (** User-configured [[i18n]] and [[status]] overrides. *)
  tooltip_icons : (string * string) list;
      (** Inline icon mappings ([key -> image filename]) from [[icons]], used
          with [:key:] and [:key[tooltip]:] syntax. *)
  glossary_file : string option;
      (** Path to the global glossary file, used to detect when the current page
          should render as a {!Doc_ir.Glossary_table}. *)
}

val from_markdown :
  options:options ->
  index:Index.t ->
  on_broken_link:(Index.broken_link -> unit) ->
  src_dir:string ->
  src_file:string ->
  current_slug:string ->
  lang:I18n.lang option ->
  content:string ->
  Doc_ir.document
(** Transforms a plain Markdown file into a {!Doc_ir.document}. *)

val from_catala :
  options:options ->
  index:Index.t ->
  on_broken_link:(Index.broken_link -> unit) ->
  src_dir:string ->
  src_file:string ->
  current_slug:string ->
  Catala_bridge.extracted ->
  Doc_ir.document
(** Transforms the structured output of {!Catala_bridge.extract} into a
    {!Doc_ir.document}. *)
