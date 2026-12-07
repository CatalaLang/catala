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

let render_title = Markdown.render_title
let render_link = Markdown.render_link
let render_image = Markdown.render_image
let render_toc = Markdown.render_toc

let render_badge ~color:_ ~key ~label ~kind:_ =
  Printf.sprintf "**%s:** %s" key label

let render_details ~open_:_ ~summary ~body =
  Printf.sprintf "**%s**\n\n%s\n" summary (String.trim body)

let render_admonition ~icons:_ ~kind:_ ~adm_type:_ ~title ~body =
  Printf.sprintf "> **%s**\n>\n%s\n\n" title (Markdown_backend.quote_lines body)

let render_abbr ~term ~definition:_ ~is_code =
  if is_code then Markdown_backend.render_code_span term else term

let render_footer ~ctx ~current_slug ~backlinks ~rel_src_path ~git_info =
  Markdown_backend.footer ~ctx ~source_prefix:"> "
    ~backlinks_block:
      (Markdown_backend.linked_backlinks_block ~render_link ~render_details
         ~current_slug)
    ~backlinks ~rel_src_path ~git_info

let finalize ~out_dir:_ ~pages:_ = []
