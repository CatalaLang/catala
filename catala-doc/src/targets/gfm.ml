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
let render_badge = Markdown.render_badge
let render_link = Markdown.render_link
let render_image = Markdown.render_image
let render_toc = Markdown.render_toc
let render_details = Markdown.render_details
let render_abbr = Markdown.render_abbr
let render_footer = Markdown.render_footer
let finalize = Markdown.finalize

let gfm_alert_tag adm_type =
  match String.lowercase_ascii adm_type with
  | "tip" | "hint" -> "TIP"
  | "important" | "abstract" -> "IMPORTANT"
  | "warning" | "attention" -> "WARNING"
  | "danger" | "caution" | "error" | "bug" | "failure" -> "CAUTION"
  | _ -> "NOTE"

let render_admonition ~icons:_ ~kind ~adm_type ~title ~body =
  match kind with
  | `Note ->
    let tag = gfm_alert_tag adm_type in
    let title_line =
      if
        String.uppercase_ascii (String.trim title) = tag
        || String.trim title = ""
      then ""
      else Printf.sprintf "> **%s**\n>\n" title
    in
    Printf.sprintf "> [!%s]\n%s%s\n\n" tag title_line
      (Markdown_backend.quote_lines body)
  | `Collapsible -> render_details ~open_:false ~summary:title ~body ^ "\n"
  | `Open_collapsible -> render_details ~open_:true ~summary:title ~body ^ "\n"
