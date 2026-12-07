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

let admonition_icon = function
  | "note" -> ":spiral_notepad:"
  | "abstract" -> ":notebook:"
  | "tip" -> ":bulb:"
  | "info" -> ":information_source:"
  | "success" -> ":white_check_mark:"
  | "warning" -> ":warning:"
  | "danger" -> ":rotating_light:"
  | "question" -> ":question:"
  | "example" -> ":test_tube:"
  | "bug" -> ":beetle:"
  | "quote" -> ":left_speech_bubble:"
  | "failure" -> ":x:"
  | _ -> "📌"

let is_absolute_target slug =
  Target.is_external_url slug
  || Target.is_anchor slug
  || String.starts_with ~prefix:"/" slug

let root_slug s =
  let prefix = if is_absolute_target s then "" else "/" in
  prefix ^ Markdown_backend.encode_md_dest s

let anchor_suffix = function
  | Some a when String.trim a <> "" -> "#" ^ String.trim a
  | _ -> ""

let render_link ~current_slug:_ ~target ~alias ~is_embed =
  let embed_prefix = if is_embed then "!" else "" in
  let dest, default_label =
    match target with
    | Doc_ir.Internal_page { slug; anchor } ->
      root_slug slug ^ anchor_suffix anchor, Catala_utils.File.basename slug
    | Doc_ir.Internal_asset { slug; fragment } ->
      root_slug slug ^ anchor_suffix fragment, Catala_utils.File.basename slug
    | Doc_ir.Same_page_anchor a -> "#" ^ String.trim a, a
    | Doc_ir.External_url u -> Markdown_backend.encode_md_dest u, u
    | Doc_ir.Unresolved s -> root_slug s, Catala_utils.File.basename s
  in
  let label =
    match alias with
    | Some al when String.trim al <> "" -> String.trim al
    | _ -> default_label
  in
  Printf.sprintf "%s[%s](%s)" embed_prefix label dest

let render_image ~current_slug:_ ~target_slug ~alt ~title ~is_icon:_ =
  let title_attr =
    match title with
    | Some t when String.trim t <> "" ->
      Printf.sprintf " \"%s\""
        (Markdown_backend.escape_title_attr (String.trim t))
    | _ -> ""
  in
  let prefix = if is_absolute_target target_slug then "" else "/" in
  Printf.sprintf "![%s](%s%s%s)" alt prefix
    (Markdown_backend.encode_md_dest target_slug)
    title_attr

let render_toc () = "[[_TOC_]]"

let render_admonition ~icons ~kind ~adm_type ~title ~body =
  let icon =
    match Catala_utils.String.Map.find_opt (I18n.casefold adm_type) icons with
    | Some custom -> custom
    | None -> admonition_icon (String.lowercase_ascii adm_type)
  in
  let quoted_body = Markdown_backend.quote_lines body in
  match kind with
  | `Note -> Printf.sprintf "> %s **%s**\n>\n%s\n\n" icon title quoted_body
  | `Collapsible ->
    Printf.sprintf
      "> <details>\n\
       > <summary>%s <b>%s</b></summary>\n\
       >\n\
       %s\n\
       >\n\
       > </details>\n\n"
      icon title quoted_body
  | `Open_collapsible ->
    Printf.sprintf
      "> <details open>\n\
       > <summary>%s <b>%s</b></summary>\n\
       >\n\
       %s\n\
       >\n\
       > </details>\n\n"
      icon title quoted_body

let render_details ~open_ ~summary ~body =
  let open_attr = if open_ then " open" else "" in
  Printf.sprintf
    "<details%s>\n<summary><b>%s</b></summary>\n\n%s\n\n</details>\n" open_attr
    summary (String.trim body)

let render_abbr = Markdown_backend.html_abbr

let render_footer ~ctx ~current_slug:_ ~backlinks ~rel_src_path ~git_info =
  let backlinks_block ~cfg ~lang links =
    let links_md =
      List.map
        (fun ({ slug; title } : Doc_ir.backlink) ->
          Printf.sprintf "- [%s](/%s)" title
            (Markdown_backend.encode_md_dest slug))
        links
      |> String.concat "\n"
    in
    Printf.sprintf
      "<details>\n<summary><b>:link: %s</b></summary>\n\n%s\n\n</details>\n"
      (I18n.backlinks_summary ~cfg lang ~count:(List.length links))
      links_md
  in
  Markdown_backend.footer ~ctx ~source_prefix:"> :page_with_curl: "
    ~backlinks_block ~backlinks ~rel_src_path ~git_info

let finalize ~out_dir:_ ~pages:_ = []
