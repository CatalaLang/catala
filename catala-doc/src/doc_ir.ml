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

type link_target =
  | Internal_page of { slug : string; anchor : string option }
  | Internal_asset of { slug : string; fragment : string option }
  | Same_page_anchor of string
  | External_url of string
  | Unresolved of string

type inline =
  | Text of string
  | Code_span of string
  | Code_fence of string
  | Link of { target : link_target; label : inline list; is_embed : bool }
  | Image of {
      target_slug : string;
      alt : string;
      title : string option;
      is_icon : bool;
    }
  | Abbr of { term : string; definition : string; is_code : bool }
  | Toc

type usage = {
  module_name : string;
  target_slug : string option;
  alias : string option;
}

type status_badge = { key : string; label : string; kind : I18n.status_kind }
type admonition_kind = [ `Note | `Collapsible | `Open_collapsible ]

type include_kind =
  | Catala_include of { target_slug : string; label : string }
  | Pdf_include of {
      target_slug : string option;
      filename : string;
      page : int option;
    }
  | Legislative_ref of { text : string; is_url : bool }

type block =
  | Heading of { level : int; title : string }
  | Prose of inline list
  | Code_block of { is_metadata : bool; code : string }
  | Admonition of {
      kind : admonition_kind;
      adm_type : string;
      title : string;
      body : block list;
    }
  | Include of include_kind
  | Glossary_table of (string * string) list

type backlink = { slug : string; title : string }

type document = {
  lang : I18n.lang;
  current_slug : string;
  rel_src_path : string;
  module_name : string option;
  title : string option;
  status : status_badge option;
  usages : usage list;
  blocks : block list;
  backlinks : backlink list;
  git_info : Index.git_info option;
}

let default_link_label = function
  | Internal_page { slug; _ } | Internal_asset { slug; _ } ->
    Catala_utils.File.basename slug
  | Same_page_anchor a -> a
  | External_url u -> u
  | Unresolved s -> Catala_utils.File.basename s
