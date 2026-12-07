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

(** Project-wide documentation index: file walking, slug normalization, link
    resolution, global glossary, Git history cache, and diagnostics (broken
    links and ambiguous page names). *)

type git_info = { author : string; date : string; hash : string }
(** Last-commit metadata for a source file, shown in page footers. *)

type broken_link = {
  src_file : string option;
  line : int option;
  target : string;
}
(** Diagnostic reported whenever {!resolve_link} cannot resolve a link. *)

type resolved_target =
  | Page of string
  | Asset of string
  | External of string
  | Anchor of string
  | Unresolved of string
      (** Typed result of resolving a raw link target against {!t}. *)

type t
(** Immutable, read-only project lookup index. *)

val empty : t
(** Empty index (useful for tests). *)

val ambiguous_names : t -> (string * string * string) list
(** Pages sharing the same bare stem in discovery order:
    [(name, shadowed_slug, winning_slug)]. *)

val global_glossary : t -> string Catala_utils.String.Map.t * Re.re option
(** Pre-compiled lookup map and regex for the global glossary. *)

val detected_lang : t -> I18n.lang option
(** Most frequent Catala source language among indexed [.catala_<lang>] files,
    or [None] if none were found. *)

val image_exts : string list
(** Lowercase image extensions ([png], [jpg], [jpeg], [svg], [gif]) without
    leading dots, matching {!Catala_utils.File.extension}. *)

val compile_glossary_re : string Catala_utils.String.Map.t -> Re.re option
(** Compiles a single regex matching all keys of the given glossary map, ordered
    longest-first so longer terms win over prefixes. Returns [None] if the map
    is empty. *)

val normalize_slashes : string -> string
(** Converts Windows backslashes ['\\'] to POSIX forward slashes ['/']. *)

val rel_posix : dir:string -> string -> string
(** Returns [path] relative to [dir] with POSIX forward slashes. *)

val resolve_existing_file : src_dir:string -> string -> string option
(** Resolves [path] as-is if it exists, or relative to [src_dir] if relative and
    present. *)

val resolve_glossary_file :
  src_dir:string ->
  ?extra_ignored_dirs:string list ->
  ?extra_ignored_files:string list ->
  string option ->
  string option
(** Resolves an explicit glossary path if provided, or auto-discovers a glossary
    file matching {!I18n.glossary_filenames} under [src_dir]. *)

val strip_cr : string -> string
(** Removes a single trailing ['\r'] from a line (for CRLF inputs). *)

val strip_leading_slash : string -> string
(** Removes a single leading ['/'] if present. *)

val extract_base_stem : string -> string
(** Returns the page stem of [path] by taking its basename and stripping only
    known Catala/Markdown compound extensions ([.catala_<lang>.md],
    [.catala_<lang>], [.catala], [.md]).

    Other dotted suffixes are preserved so sibling files stay distinct: e.g.
    [foo.catala_fr.md] -> ["foo"], [foo.spec.md] -> ["foo.spec"], [readme.md] ->
    ["readme"]. *)

val is_external_url : string -> bool
(** [true] for external URL schemes ([http://], [https://], [mailto:], [ftp:],
    [file:]). *)

val is_anchor : string -> bool
(** [true] for same-page fragment anchors ([#...]). *)

val make_slug : rel_dir:string -> stem:string -> string
(** Builds the canonical page path relative to [out_dir] (e.g.
    ["guides/intro"]). Used by every backend to compute relative links,
    backlinks, and symbol targets. *)

val fold_files :
  src_dir:string ->
  ?extra_ignored_dirs:string list ->
  ?extra_ignored_files:string list ->
  ('a -> rel_dir:string -> filename:string -> full_path:string -> 'a) ->
  'a ->
  'a
(** Pure fold over all non-ignored files under [src_dir] in sorted order. *)

val walk_files :
  src_dir:string ->
  ?extra_ignored_dirs:string list ->
  ?extra_ignored_files:string list ->
  (rel_dir:string -> filename:string -> full_path:string -> unit) ->
  unit
(** Recursively walks [src_dir] in sorted order, skipping hidden/ignored
    directories and files, and invokes the callback for every remaining file. *)

val find_asset_opt : t -> string -> string option
(** Looks up an indexed static asset (image, PDF, icon) by path or filename,
    case- and accent-insensitive. *)

val resolve_link :
  ?on_broken_link:(broken_link -> unit) ->
  ?src_file:string ->
  ?current_dir:string ->
  ?line:int ->
  t ->
  string ->
  resolved_target
(** Resolves a raw link target to a typed {!resolved_target}. Invokes
    [on_broken_link] (when provided) if resolution fails and the target is not
    ignored. *)

val resolve_target :
  ?on_broken_link:(broken_link -> unit) ->
  ?src_file:string ->
  ?current_dir:string ->
  ?line:int ->
  t ->
  string ->
  string
(** String-returning wrapper around {!resolve_link}. *)

val resolve_target_opt : ?current_dir:string -> t -> string -> string option
(** Pure variant of {!resolve_link}: returns [Some slug] on a page/asset match
    or [None] without reporting a broken link. *)

val git_lines : cwd:string -> string list -> string list
(** Runs [git -C cwd <args>] with stderr silenced and returns its stdout lines,
    or [[]] on failure. *)

val build :
  src_dir:string ->
  glossary_file:string option ->
  ?extra_ignored_dirs:string list ->
  ?extra_ignored_files:string list ->
  unit ->
  t
(** Scans [src_dir] to construct the full {!t}: indexes all doc pages and
    assets, records ambiguous basenames, preloads Git history, and loads the
    global glossary. Backlinks are computed from the parsed IR. *)

val get_git_info : t -> src_dir:string -> src_file:string -> git_info option
(** Returns the preloaded last-commit {!git_info} for [src_file] from
    [t.git_cache], or [None] if the file is untracked or outside a Git repo. *)

type serializable
(** Marshal-safe snapshot of {!t} (omitting compiled [Re.re] closures). *)

val to_serializable : t -> serializable
(** Converts an index into a marshal-safe snapshot. *)

val of_serializable : serializable -> t
(** Restores an index from a snapshot, recompiling the global glossary regex. *)
