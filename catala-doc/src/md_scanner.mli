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

(** Markdown scanner for inline links, wikilinks, images, code spans/fences, and
    MkDocs-style admonitions.

    Preserves untouched Markdown prose verbatim and tracks 1-based line numbers
    for diagnostics. *)

type inline_token =
  | Plain of string
  | Code_fence of string
  | Code_span of string
  | Wikilink of {
      is_embed : bool;
      target : string;
      anchor : string option;
      alias : string option;
      line : int;
    }
  | Md_link of {
      is_embed : bool;
      raw : string;
      label : inline_token list;
      url : string;
      anchor : string option;
      title : string option;
      line : int;
    }

type block_chunk =
  | Prose_chunk of { text : string; start_line : int }
  | Heading_chunk of { level : int; title : string }
  | Admonition_chunk of {
      kind : [ `Note | `Collapsible | `Open_collapsible ];
      adm_type : string;
      custom_title : string option;
      body : block_chunk list;
    }

type fence = { ch : char; len : int; info : string }
(** CommonMark fenced code block marker, with the delimiter character, fence
    length, and trimmed info string. *)

val fence_marker : string -> fence option
(** Detects a CommonMark fenced code block opener/closer. *)

val scan_inlines :
  ?start_line:int -> ?allow_links:bool -> string -> inline_token list
(** Scans inline Markdown tokens from [text].

    When [allow_links] is [false], nested links are not parsed, while images and
    code spans still are. *)

val plain_text_of_inlines : inline_token list -> string
(** Extracts the raw text representation of a scanned inline token list. *)

val step_fence : (char * int) option -> string -> bool * (char * int) option
(** Advances fenced-code-block state [(fence_char, fence_len) option] by one
    line. *)

val scan_admonitions : ?start_line:int -> string -> block_chunk list
(** Splits prose into alternating [Prose_chunk] and [Admonition_chunk] blocks.
*)

val split_pipe_cells : string -> string list option
(** Splits a Markdown pipe-table row into cell strings. Returns [None] if the
    line does not start with ['|']. *)

val is_separator_cell : string -> bool
(** [true] if [cell] is a valid Markdown table alignment separator. *)

val parse_abbr_def_line : string -> (string * string) option
(** Parses a single [*[TERM]: definition] line, returning [Some (term, def)]. *)

val strip_local_abbrs : string -> (string * string) list * string
(** Extracts [*[TERM]: definition] lines outside fenced code blocks, returning
    [(raw_defs, cleaned_text)] with unescaped definitions. *)
