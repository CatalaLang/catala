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

(** Target-independent intermediate representation (IR) for parsed Catala and
    Markdown documentation pages.

    Frontends ({!Catala_bridge} + {!Transform}) produce a {!document}; backends
    ({!Target.BACKEND}) emit it to Markdown dialects or HTML5. *)

(** Destination of a {!Link}, classified at parse/resolution time so backends
    never guess whether a target is a doc page, static asset or external URL. *)
type link_target =
  | Internal_page of { slug : string; anchor : string option }
  | Internal_asset of { slug : string; fragment : string option }
  | Same_page_anchor of string
  | External_url of string
  | Unresolved of string

(** Inline element inside prose or link labels. *)
type inline =
  | Text of string  (** Raw Markdown prose text (not target-escaped). *)
  | Code_span of string  (** Inline code content (single or multi-backtick). *)
  | Code_fence of string
      (** Raw fenced code block ([```]/[~~~]) found inside Markdown prose,
          preserved verbatim. *)
  | Link of {
      target : link_target;
      label : inline list;
          (** Rich link label (may contain nested {!Image} or {!Code_span});
              empty means the backend should fall back to the target basename.
          *)
      is_embed : bool;  (** [true] for embedded wikilinks ([![[...]]]). *)
    }
  | Image of {
      target_slug : string;  (** Resolved asset slug or external image URL. *)
      alt : string;  (** Alternative text. *)
      title : string option;  (** Optional tooltip/title string. *)
      is_icon : bool;  (** [true] for inline [[:key:]] / [[:key[tip]:]] icons. *)
    }
  | Abbr of { term : string; definition : string; is_code : bool }
      (** Glossary abbreviation tooltip ([*[TERM]: Definition]). Both [term] and
          [definition] are raw unescaped UTF-8 strings; backends escape them at
          emit time. *)
  | Toc  (** Table-of-contents placeholder ([[[_TOC_]]] / [[TOC]]). *)

type usage = {
  module_name : string;  (** Imported Catala module name. *)
  target_slug : string option;
      (** Resolved doc page slug if the module exists in this project. *)
  alias : string option;  (** Optional [> Using Foo as F] alias. *)
}
(** Module dependency declared via [> Using ...] / [> Usage de ...]. *)

type status_badge = { key : string; label : string; kind : I18n.status_kind }
(** Normalized status metadata extracted from YAML frontmatter. *)

type admonition_kind = [ `Note | `Collapsible | `Open_collapsible ]
(** Admonition display style: fixed ([!!!]), collapsed ([???]), or expanded
    collapsible ([???+]). *)

(** Inclusions parsed from Catala literate prose ([> Include:]). *)
type include_kind =
  | Catala_include of { target_slug : string; label : string }
      (** Link to an included Catala file. *)
  | Pdf_include of {
      target_slug : string option;
      filename : string;
      page : int option;
    }  (** Reference to a PDF document, optionally with [#page=N]. *)
  | Legislative_ref of { text : string; is_url : bool }
      (** Legislative text reference or URL. *)

(** Top-level block inside a {!document}. *)
type block =
  | Heading of { level : int; title : string }
  | Prose of inline list
  | Code_block of {
      is_metadata : bool;
          (** [true] for [catala-metadata] blocks, [false] for [catala] blocks.
          *)
      code : string;  (** Verbatim Catala source code. *)
    }
  | Admonition of {
      kind : admonition_kind;
      adm_type : string;
          (** Lowercase admonition type (["note"], ["tip"], ...). *)
      title : string;  (** Resolved display title. *)
      body : block list;
    }
  | Include of include_kind
  | Glossary_table of (string * string) list
      (** Sorted [(term, definition)] table emitted on glossary pages. *)

type backlink = {
  slug : string;  (** Logical slug of the linking page. *)
  title : string;  (** Display title of the linking page. *)
}

type document = {
  lang : I18n.lang;  (** Detected or default language of this document. *)
  current_slug : string;
      (** Canonical extensionless page slug relative to [out_dir]. *)
  rel_src_path : string;  (** POSIX source path relative to [src_dir]. *)
  module_name : string option;  (** Declared [> Module Name], if any. *)
  title : string option;
      (** Page title from frontmatter [title:] or module name. *)
  status : status_badge option;  (** Frontmatter status badge, if recognized. *)
  usages : usage list;  (** Module imports in declaration order. *)
  blocks : block list;  (** Ordered document body blocks. *)
  backlinks : backlink list;  (** Sorted pages linking to this page. *)
  git_info : Index.git_info option;  (** Last-commit metadata, if available. *)
}

val default_link_label : link_target -> string
(** Fallback display label for a {!link_target} when no explicit alias/label is
    provided. *)
