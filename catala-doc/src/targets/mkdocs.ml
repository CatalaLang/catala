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

let render_title = Markdown_backend.frontmatter_title
let render_badge = Markdown_backend.shields_badge
let render_link = Markdown_backend.render_relative_link

let render_image ~current_slug ~target_slug ~alt ~title ~is_icon =
  let base =
    Markdown_backend.render_relative_image ~current_slug ~target_slug ~alt
      ~title ~is_icon
  in
  if is_icon then
    base ^ "{ style=\"width:1.15em;height:1.15em;vertical-align:-0.18em\" }"
  else base

let render_toc () = "[TOC]"

let indent_lines body =
  String.split_on_char '\n' (String.trim body)
  |> List.map (fun line -> if String.trim line = "" then "" else "    " ^ line)
  |> String.concat "\n"

let escape_title s =
  let buf = Buffer.create (String.length s) in
  String.iter
    (function
      | '\\' -> Buffer.add_string buf "\\\\"
      | '"' -> Buffer.add_string buf "\\\""
      | c -> Buffer.add_char buf c)
    s;
  Buffer.contents buf

let render_admonition ~icons:_ ~kind ~adm_type ~title ~body =
  let marker =
    match kind with
    | `Note -> "!!!"
    | `Collapsible -> "???"
    | `Open_collapsible -> "???+"
  in
  Printf.sprintf "%s %s \"%s\"\n%s\n\n" marker adm_type (escape_title title)
    (indent_lines body)

let render_details ~open_ ~summary ~body =
  let marker = if open_ then "???+" else "???" in
  Printf.sprintf "%s note \"%s\"\n%s\n" marker (escape_title summary)
    (indent_lines body)

let render_abbr = Markdown_backend.html_abbr

let render_footer ~ctx ~current_slug ~backlinks ~rel_src_path ~git_info =
  Markdown_backend.footer ~ctx ~source_prefix:"> "
    ~backlinks_block:
      (Markdown_backend.linked_backlinks_block ~render_link ~render_details
         ~current_slug)
    ~backlinks ~rel_src_path ~git_info

let finalize ~out_dir:_ ~pages:_ = []
