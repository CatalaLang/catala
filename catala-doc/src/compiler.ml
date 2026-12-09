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

type source_kind = Catala | Markdown | Asset

let classify_file (path : File.t) : source_kind =
  let name = File.basename path in
  let ext = File.extension name in
  if Option.is_some (List.assoc_opt ext Cli.extensions) then Catala
  else if String.ends_with ~suffix:".md" (String.lowercase_ascii name) then
    Markdown
  else Asset

let parse_to_ir
    ~options
    ~index
    ~on_broken_link
    ~src_dir
    ~current_slug
    ~strict
    ?(ignore_tests = false)
    (path : File.t) : Doc_ir.document option =
  match classify_file path with
  | Catala -> (
    let rel_src_path = Index.rel_posix ~dir:src_dir path in
    try
      let extracted =
        Catala_bridge.extract ~index ~on_broken_link ~src_file:rel_src_path path
      in
      if ignore_tests && extracted.is_test_only then None
      else if extracted.items = [] && extracted.module_name = None then None
      else
        Some
          (Transform.from_catala ~options ~index ~on_broken_link ~src_dir
             ~src_file:path ~current_slug extracted)
    with (Message.CompilerError _ | Message.CompilerErrors _) as exn ->
      if strict then raise exn
      else (
        Message.warning
          "Failed to parse Catala file %s; falling back to raw Markdown." path;
        let raw_md = File.contents path in
        if raw_md = "" then None
        else
          Some
            (Transform.from_markdown ~options ~index ~on_broken_link ~src_dir
               ~src_file:path ~current_slug
               ~lang:(I18n.detect_from_filename path)
               ~content:raw_md)))
  | Markdown ->
    let raw_md = File.contents path in
    if raw_md = "" then None
    else
      Some
        (Transform.from_markdown ~options ~index ~on_broken_link ~src_dir
           ~src_file:path ~current_slug ~lang:None ~content:raw_md)
  | Asset -> None
