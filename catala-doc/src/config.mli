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

(** Configuration loader for [catala-doc] ([docgen.toml]). *)

type repo = {
  url : string;  (** Base repository URL for source links. *)
  branch : string;  (** Repository branch (default: ["main"]). *)
  blob_template : string option;
      (** Optional URL template for source-file links, supporting [{url}],
          [{branch}], and [{path}] placeholders (inferred from [url] if
          omitted). *)
}

type t = {
  target : string;  (** Target name (default: ["html"]). *)
  src_dir : string;  (** Source directory to scan (default: ["."]). *)
  out_dir : string;  (** Output directory (default: ["_build/doc"]). *)
  glossary : string option;
      (** Optional path to a global glossary Markdown file. *)
  css : string option;
      (** Optional custom CSS file appended when [target = "html"]. *)
  lang : I18n.lang option;
      (** Default language for plain [.md] files ([`En], [`Fr], [`Pl]). *)
  strict : bool;  (** Fail on Catala parse errors or broken links. *)
  clean : bool;
      (** Remove stale generated files tracked in [.catala-doc-manifest]. *)
  export_metadata : bool;
      (** Emit [catala-doc-metadata.json] (auto-enabled when
          [post_hooks <> []]). *)
  post_hooks : string list;
      (** Shell commands run after build (from [[hooks].post]). *)
  repo : repo option;
      (** Optional repository configuration for footer source-file links (from
          [[repo]]). *)
  extra_ignored_dirs : string list;  (** Extra ignored directory names. *)
  extra_ignored_files : string list;  (** Extra ignored filenames. *)
  ignore_tests : bool;
      (** Skip [.catala_*] files that only define [#[test]] scopes (from
          [[ignore].tests] or [ignore_tests]). *)
  icons : (string * string) list;
      (** Inline icon mappings ([:key:] / [:key[tooltip]:]). *)
  admonition_icons : (string * string) list;
      (** Admonition icon overrides ([gitlab-wiki] and [html]). *)
  i18n_overrides : (string * string) list;
      (** UI label overrides from [[i18n]]. *)
  status_aliases : (string * string) list;
      (** Custom frontmatter status -> kind mappings from [[status]]. *)
  status_colors : (string * string) list;
      (** Custom badge colors per status kind from [[status_colors]] (CSS color
          name or hex, e.g. ["#2e7d32"] or ["purple"]). *)
}

val default : t
(** Default configuration used when no config file is found. *)

val load : ?config_file:string -> ?project_root:string -> unit -> t
(** Loads configuration from [config_file] (if given), or auto-discovers
    [docgen.toml] in [project_root] (default ["."]). Relative paths inside the
    config file ([src_dir], [out_dir], [glossary], [css]) are resolved relative
    to the config file's directory. Returns {!default} if no config is found. *)
