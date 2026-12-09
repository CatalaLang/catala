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

let render_title t = Printf.sprintf "# %s\n\n" t
let render_badge = Markdown.render_badge
let render_link = Markdown.render_link
let render_image = Markdown.render_image
let render_toc = Markdown.render_toc
let render_details = Markdown.render_details
let render_admonition = Markdown.render_admonition
let render_abbr = Markdown.render_abbr
let render_footer = Markdown.render_footer

let finalize ~out_dir ~pages =
  let open Catala_utils in
  let has_user_summary =
    List.exists
      (fun (p : Target.page_info) ->
        String.lowercase_ascii p.rel_path = "summary.md")
      pages
  in
  if has_user_summary then []
  else
    let summary_path = File.(out_dir / "SUMMARY.md") in
    let sorted =
      pages
      |> List.filter (fun (p : Target.page_info) ->
          String.lowercase_ascii p.rel_path <> "summary.md")
      |> List.sort (fun (a : Target.page_info) (b : Target.page_info) ->
          String.compare a.rel_path b.rel_path)
    in
    let lines =
      "# Summary"
      :: ""
      :: List.map
           (fun (p : Target.page_info) ->
             let safe_title =
               String.split_on_char ']' p.title |> String.concat "\\]"
             in
             Printf.sprintf "- [%s](%s)" safe_title
               (Markdown_backend.encode_md_dest p.rel_path))
           sorted
    in
    let content = String.concat "\n" lines ^ "\n" in
    File.ensure_dir out_dir;
    File.with_out_channel ~bin:false summary_path (fun oc ->
        output_string oc content);
    ["SUMMARY.md"]
