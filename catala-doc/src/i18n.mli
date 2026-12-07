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

(** Internationalization (English, French, Polish) and user-configurable
    [[i18n]] / [[status]] label overrides for [catala-doc]. *)

open Catala_utils

type lang = Global.backend_lang
type status_kind = [ `Valid | `In_progress | `Draft | `Obsolete | `To_test ]

val status_kind_to_string : status_kind -> string
(** Canonical identifier (["valid"], ["in-progress"], ["draft"], ["obsolete"],
    ["to-test"]). *)

type t
(** Immutable configuration holding user-configured [[i18n]] label overrides and
    [[status]] frontmatter aliases. *)

val default : t
(** Empty configuration using only built-in translations. *)

val casefold : string -> string
(** Strips accents/diacritics via [Ubase] and lowercases to ASCII. Used as a
    case- and accent-insensitive lookup key. *)

val truncate_utf8 : max_chars:int -> string -> string
(** Truncates a UTF-8 string, appending ["..."] when truncated *)

val create :
  i18n:(string * string) list ->
  status:(string * string) list ->
  status_colors:(string * string) list ->
  t
(** Builds an immutable {!t} from user-configured [[i18n]] label overrides,
    [[status]] frontmatter aliases, and [[status_colors]] badge color overrides
    from [docgen.toml]. Raises a compiler error on unknown status kinds. *)

val of_string : string -> lang option
(** Parses a language code or name (["en"], ["fr"], ["pl"], ["english"],
    ["français"], ["polski"], case/accent-insensitive). *)

val to_string : lang -> string
(** Returns the two-letter ISO language code (["en"], ["fr"], ["pl"]). *)

val lexer_of_lang : lang -> (module Surface.Lexer_common.LocalisedLexer)
(** Returns Catala's localized surface lexer module for [lang]. *)

val detect_from_filename : string -> lang option
(** Detects language from a Catala file extension ([.catala_en], [.catala_fr],
    [.catala_pl], etc.). Returns [None] for plain [.md] files. *)

val detect : ?default:lang -> filename:string -> unit -> lang
(** Detects document language from the file extension ([.catala_en],
    [.catala_fr], [.catala_pl]), falling back to [default] (default [`En]) for
    plain [.md] files. *)

(** {2 Law structure & inclusion labels} *)

val inclusion_label : ?cfg:t -> lang -> string
val pdf_document_label : ?cfg:t -> lang -> string
val pdf_page_label : lang -> page:int -> string
val legislative_ref_label : ?cfg:t -> lang -> string
val external_label : ?cfg:t -> lang -> string

(** {2 Transform, admonition, status, and glossary labels} *)

val imports_summary : ?cfg:t -> lang -> count:int -> string
val alias_word : lang -> string
val catala_metadata_summary : ?cfg:t -> lang -> string
val catala_code_summary : ?cfg:t -> lang -> string
val admonition_title : ?cfg:t -> lang -> string -> string

val status_badge :
  ?cfg:t -> lang -> string -> (string * string * status_kind) option
(** [status_badge ?cfg lang raw] checks configured [[status]] aliases first,
    then built-in multilingual keywords, returning [(key, label, kind)]. *)

val status_color : ?cfg:t -> status_kind -> string option
(** Returns the user-configured color override from [[status_colors]] for the
    given {!status_kind}, if any. *)

val glossary_col_term : ?cfg:t -> lang -> string
val glossary_col_definition : ?cfg:t -> lang -> string

(** {2 HTML site labels} *)

val html_doc_index_title : ?cfg:t -> lang -> string
val html_index_crumb : ?cfg:t -> lang -> string
val html_search_placeholder : ?cfg:t -> lang -> string
val html_no_results : ?cfg:t -> lang -> string

(** {2 Multilingual frontmatter & glossary patterns} *)

val status_frontmatter_keys : string list
val glossary_filenames : string list

(** {2 Footer labels} *)

val backlinks_summary : ?cfg:t -> lang -> count:int -> string
val source_file_label : ?cfg:t -> lang -> string

val last_updated : lang -> date:string -> author:string -> hash:string -> string
(** [author] and [hash] are inserted verbatim: the target decides how to style
    them. *)
