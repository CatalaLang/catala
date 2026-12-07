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

(** Bridge between Catala's surface parser ([Surface.Parser_driver]) and the
    documentation pipeline.

    Extracts module metadata, non-inlined [> Include:] directives and verbatim
    code blocks. *)

type raw_item =
  | Raw_heading of { level : int; title : string; end_line : int option }
  | Raw_text of string
  | Raw_code_block of {
      is_metadata : bool;
      code : string;
      end_line : int option;
    }
  | Raw_include of { kind : Doc_ir.include_kind; end_line : int option }

type extracted = {
  lang : I18n.lang;
  module_name : string option;
  module_is_external : bool;
  is_test_only : bool;
  usages : (string * string option) list;
  items : raw_item list;
}

val extract :
  index:Index.t ->
  ?on_broken_link:(Index.broken_link -> unit) ->
  ?src_file:string ->
  string ->
  extracted
(** Parses a [.catala_*] source file without inlining [> Include:] targets,
    returning module metadata, imports, and ordered {!raw_item}s. *)
