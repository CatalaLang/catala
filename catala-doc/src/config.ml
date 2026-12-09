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

open Catala_utils

type repo = { url : string; branch : string; blob_template : string option }

type t = {
  target : string;
  src_dir : string;
  out_dir : string;
  glossary : string option;
  css : string option;
  lang : I18n.lang option;
  strict : bool;
  clean : bool;
  export_metadata : bool;
  post_hooks : string list;
  repo : repo option;
  extra_ignored_dirs : string list;
  extra_ignored_files : string list;
  ignore_tests : bool;
  icons : (string * string) list;
  admonition_icons : (string * string) list;
  i18n_overrides : (string * string) list;
  status_aliases : (string * string) list;
  status_colors : (string * string) list;
}

let default =
  {
    target = "html";
    src_dir = ".";
    out_dir = "_build/doc";
    glossary = None;
    css = None;
    lang = None;
    strict = false;
    clean = false;
    export_metadata = false;
    post_hooks = [];
    repo = None;
    extra_ignored_dirs = [];
    extra_ignored_files = [];
    ignore_tests = true;
    icons = [];
    admonition_icons = [];
    i18n_overrides = [];
    status_aliases = [];
    status_colors = [];
  }

let get_opt_string toml path = Otoml.find_opt toml Otoml.get_string path
let get_opt_bool toml path = Otoml.find_opt toml Otoml.get_boolean path

let get_opt_string_list toml path =
  Otoml.find_opt toml (Otoml.get_array Otoml.get_string) path

let get_string_table toml path =
  match Otoml.find_opt toml Otoml.get_table path with
  | None -> []
  | Some entries ->
    List.map
      (fun (k, v) ->
        try k, Otoml.get_string v
        with Otoml.Type_error msg ->
          Message.error "Invalid value for %s.%s in docgen config: %s"
            (String.concat "." path) k msg)
      entries

let resolve_path ~base_dir p =
  if (not (Filename.is_relative p)) || base_dir = "." || base_dir = "" then p
  else File.(base_dir / p) |> File.clean_path

let parse_lang s =
  match I18n.of_string s with
  | Some l -> l
  | None -> Message.error "Unknown language: %s (expected: en, fr, pl)" s

let parse_table ~path ~base_dir toml =
  try
    {
      target =
        Option.value (get_opt_string toml ["target"]) ~default:default.target;
      src_dir =
        (match get_opt_string toml ["src_dir"] with
        | Some s -> resolve_path ~base_dir s
        | None -> default.src_dir);
      out_dir =
        (match get_opt_string toml ["out_dir"] with
        | Some o -> resolve_path ~base_dir o
        | None -> default.out_dir);
      glossary =
        Option.map (resolve_path ~base_dir) (get_opt_string toml ["glossary"]);
      css = Option.map (resolve_path ~base_dir) (get_opt_string toml ["css"]);
      lang = Option.map parse_lang (get_opt_string toml ["lang"]);
      strict =
        Option.value (get_opt_bool toml ["strict"]) ~default:default.strict;
      clean = Option.value (get_opt_bool toml ["clean"]) ~default:default.clean;
      export_metadata =
        Option.value
          (get_opt_bool toml ["export_metadata"])
          ~default:default.export_metadata;
      post_hooks =
        Option.value (get_opt_string_list toml ["hooks"; "post"]) ~default:[];
      repo =
        Option.map
          (fun url ->
            {
              url;
              branch =
                Option.value
                  (get_opt_string toml ["repo"; "branch"])
                  ~default:"main";
              blob_template = get_opt_string toml ["repo"; "blob_template"];
            })
          (get_opt_string toml ["repo"; "url"]);
      extra_ignored_dirs =
        Option.value (get_opt_string_list toml ["ignore"; "dirs"]) ~default:[];
      extra_ignored_files =
        Option.value (get_opt_string_list toml ["ignore"; "files"]) ~default:[];
      ignore_tests =
        (match get_opt_bool toml ["ignore"; "tests"] with
        | Some b -> b
        | None ->
          Option.value
            (get_opt_bool toml ["ignore_tests"])
            ~default:default.ignore_tests);
      icons = get_string_table toml ["icons"];
      admonition_icons = get_string_table toml ["admonition_icons"];
      i18n_overrides = get_string_table toml ["i18n"];
      status_aliases = get_string_table toml ["status"];
      status_colors = get_string_table toml ["status_colors"];
    }
  with Otoml.Type_error msg ->
    Message.error "Type error in docgen configuration %s: %s" path msg

let parse_file path =
  let toml =
    try Otoml.Parser.from_file path with
    | Otoml.Parse_error (Some (li, col), msg) ->
      Message.error
        ~pos:(Pos.from_info path li col li (col + 1))
        "Error in docgen configuration:@ %a" Format.pp_print_text msg
    | Otoml.Parse_error (None, msg) ->
      Message.error "Error in docgen configuration %s:@ %a" path
        Format.pp_print_text msg
    | Sys_error msg ->
      Message.error "Cannot read docgen configuration %s: %s" path msg
  in
  let base_dir = File.dirname path in
  parse_table ~path ~base_dir toml

let load ?config_file ?(project_root = ".") () =
  match config_file with
  | Some path ->
    if not (Sys.file_exists path) then
      Message.error "Docgen configuration file not found: %s" path;
    parse_file path
  | None ->
    let docgen_toml = File.(project_root / "docgen.toml") in
    if Sys.file_exists docgen_toml then parse_file docgen_toml else default
