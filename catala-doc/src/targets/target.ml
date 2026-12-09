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

type page_info = {
  rel_path : string;
  label : string;
  title : string;
  headings : string list;
  excerpt : string;
}

type context = {
  repo : Config.repo option;
  lang : I18n.lang;
  i18n : I18n.t;
  custom_css : string option;
  admonition_icons : string String.Map.t;
}

module type BACKEND = sig
  val file_ext : string
  val emit : ctx:context -> Doc_ir.document -> string

  val finalize :
    ctx:context ->
    out_dir:Catala_utils.File.t ->
    pages:page_info list ->
    string list
end

let escape_html s =
  let buf = Buffer.create (String.length s + 16) in
  String.iter
    (function
      | '&' -> Buffer.add_string buf "&amp;"
      | '<' -> Buffer.add_string buf "&lt;"
      | '>' -> Buffer.add_string buf "&gt;"
      | '"' -> Buffer.add_string buf "&quot;"
      | '\'' -> Buffer.add_string buf "&#39;"
      | c -> Buffer.add_char buf c)
    s;
  Buffer.contents buf

let url_placeholder_re = Re.compile (Re.str "{url}")
let branch_placeholder_re = Re.compile (Re.str "{branch}")
let path_placeholder_re = Re.compile (Re.str "{path}")

let github_host_re =
  Re.Perl.compile_pat ~opts:[`Caseless] "^https?://(?:www\\.)?github\\.com/"

let source_blob_url ~(ctx : context) ~rel_src_path =
  match ctx.repo with
  | Some { Config.url; branch; blob_template } when String.trim url <> "" ->
    let trimmed = String.trim url in
    let clean_url =
      if String.ends_with ~suffix:"/" trimmed then
        String.sub trimmed 0 (String.length trimmed - 1)
      else trimmed
    in
    let template =
      match blob_template with
      | Some tmpl when String.trim tmpl <> "" -> String.trim tmpl
      | _ ->
        if Re.execp github_host_re (clean_url ^ "/") then
          "{url}/blob/{branch}/{path}"
        else "{url}/-/blob/{branch}/{path}"
    in
    let href =
      template
      |> Re.replace_string url_placeholder_re ~by:clean_url
      |> Re.replace_string branch_placeholder_re ~by:branch
      |> Re.replace_string path_placeholder_re ~by:rel_src_path
    in
    Some href
  | _ -> None

let is_external_url = Index.is_external_url
let is_anchor = Index.is_anchor

let relative_path ~from_slug ~to_slug =
  if is_external_url to_slug || is_anchor to_slug then to_slug
  else
    let strip s = Index.normalize_slashes s |> Index.strip_leading_slash in
    let dir = File.dirname (strip from_slug) in
    let rel = Index.rel_posix ~dir (strip to_slug) in
    if rel = "." then File.basename to_slug else rel
