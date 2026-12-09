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
let render_image = Markdown_backend.render_relative_image
let render_toc () = ""

let render_details ~open_ ~summary ~body =
  let open_attr = if open_ then " open" else "" in
  Printf.sprintf
    "<details%s>\n<summary><strong>%s</strong></summary>\n\n%s\n\n</details>\n"
    open_attr summary (String.trim body)

let render_abbr = Markdown_backend.html_abbr

let render_admonition ~icons:_ ~kind ~adm_type:_ ~title ~body =
  match kind with
  | `Note ->
    Printf.sprintf "> **%s**\n>\n%s\n\n" title
      (Markdown_backend.quote_lines body)
  | `Collapsible -> render_details ~open_:false ~summary:title ~body ^ "\n"
  | `Open_collapsible -> render_details ~open_:true ~summary:title ~body ^ "\n"

let render_footer ~ctx ~current_slug ~backlinks ~rel_src_path ~git_info =
  Markdown_backend.footer ~ctx ~source_prefix:"> "
    ~backlinks_block:
      (Markdown_backend.linked_backlinks_block ~render_link ~render_details
         ~current_slug)
    ~backlinks ~rel_src_path ~git_info

let finalize ~out_dir:_ ~pages:_ = []
