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

type doc_meta = {
  src_path : string;
  slug : string;
  lang : I18n.lang;
  module_name : string option;
  status : Doc_ir.status_badge option;
  usages : Doc_ir.usage list;
  backlinks : string list;
}

type page_entry = { page : Target.page_info; doc : doc_meta option }

let entry_of_page ~page (doc_opt : Doc_ir.document option) =
  let doc =
    Option.map
      (fun (d : Doc_ir.document) ->
        {
          src_path = d.rel_src_path;
          slug = d.current_slug;
          lang = d.lang;
          module_name = d.module_name;
          status = d.status;
          usages = d.usages;
          backlinks = List.map (fun (b : Doc_ir.backlink) -> b.slug) d.backlinks;
        })
      doc_opt
  in
  { page; doc }

let close_tag_re = Re.compile (Re.str "</")

let jstr s =
  Yojson.Basic.to_string (`String s)
  |> Re.replace_string close_tag_re ~by:"<\\/"

let json_opt_str = function Some s -> `String s | None -> `Null

let json_status = function
  | None -> `Null
  | Some ({ key; label; kind } : Doc_ir.status_badge) ->
    `Assoc
      [
        "key", `String key;
        "label", `String label;
        "kind", `String (I18n.status_kind_to_string kind);
      ]

let json_usage (u : Doc_ir.usage) : Yojson.Basic.t =
  `Assoc
    [
      "module_name", `String u.module_name;
      "alias", json_opt_str u.alias;
      "target_slug", json_opt_str u.target_slug;
    ]

let json_page ({ page; doc } : page_entry) : Yojson.Basic.t =
  let src_path, slug, lang, module_name, status, usages, backlinks =
    match doc with
    | None -> None, None, None, None, None, [], []
    | Some d ->
      ( Some d.src_path,
        Some d.slug,
        Some (I18n.to_string d.lang),
        d.module_name,
        d.status,
        d.usages,
        d.backlinks )
  in
  `Assoc
    [
      "rel_path", `String page.rel_path;
      "src_path", json_opt_str src_path;
      "slug", json_opt_str slug;
      "label", `String page.label;
      "title", `String page.title;
      "lang", json_opt_str lang;
      "module_name", json_opt_str module_name;
      "status", json_status status;
      "usages", `List (List.map json_usage usages);
      "headings", `List (List.map (fun s -> `String s) page.headings);
      "backlinks", `List (List.map (fun s -> `String s) backlinks);
      "excerpt", `String page.excerpt;
    ]

let write ~target ~src_dir ~out_dir ~pages =
  let sorted =
    List.sort
      (fun (a : page_entry) (b : page_entry) ->
        String.compare a.page.rel_path b.page.rel_path)
      pages
  in
  let json : Yojson.Basic.t =
    `Assoc
      [
        "target", `String target;
        "src_dir", `String src_dir;
        "out_dir", `String out_dir;
        "pages", `List (List.map json_page sorted);
      ]
  in
  let content = Yojson.Basic.pretty_to_string json ^ "\n" in
  let filename = "catala-doc-metadata.json" in
  let dest = File.(out_dir / filename) in
  File.ensure_dir out_dir;
  File.with_out_channel ~bin:false dest (fun oc -> output_string oc content);
  filename
