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

let file_ext = ".html"
let escape_html = Target.escape_html
let html_tag_re = Re.Perl.compile_pat "<[^>]+>"
let strip_html_tags s = Re.replace_string html_tag_re ~by:"" s

let raw_html_re =
  Re.Perl.compile_pat ~opts:[`Dotall]
    "(<!--.*?-->|<[a-zA-Z][a-zA-Z0-9-]*(?:\\s+(?:[^<>\"']|\"[^\"]*\"|'[^']*')*)?\\s*/?>|</[a-zA-Z][a-zA-Z0-9-]*\\s*>)"

let escape_prose_html s =
  if not (String.contains s '<') then escape_html s
  else
    let buf = Buffer.create (String.length s) in
    List.iter
      (function
        | `Text t -> Buffer.add_string buf (escape_html t)
        | `Delim g -> Buffer.add_string buf (Re.Group.get g 0))
      (Re.split_full raw_html_re s);
    Buffer.contents buf

let heading_id s =
  let folded = I18n.casefold (strip_html_tags s) in
  let buf = Buffer.create (String.length folded) in
  ignore
    (String.fold_left
       (fun prev_dash c ->
         if (c >= 'a' && c <= 'z') || (c >= '0' && c <= '9') then (
           Buffer.add_char buf c;
           false)
         else if not prev_dash then (
           Buffer.add_char buf '-';
           true)
         else prev_dash)
       true folded);
  let res = Buffer.contents buf in
  let len = String.length res in
  if len > 0 && res.[len - 1] = '-' then String.sub res 0 (len - 1) else res

let make_unique_id seen base =
  let id = if base = "" then "section" else base in
  match String.Map.find_opt id seen with
  | None -> id, String.Map.add id 1 seen
  | Some n ->
    let next = n + 1 in
    Printf.sprintf "%s-%d" id next, String.Map.add id next seen

let normalize_fragment raw =
  let a = String.trim raw in
  if a = "" then ""
  else
    let id = heading_id a in
    if id = "" then a else id

let link_href ~current_slug = function
  | Doc_ir.Internal_page { slug; anchor } -> (
    let rel =
      Target.relative_path ~from_slug:current_slug ~to_slug:(slug ^ ".html")
    in
    match anchor with
    | Some a when String.trim a <> "" -> rel ^ "#" ^ normalize_fragment a
    | _ -> rel)
  | Doc_ir.Internal_asset { slug; fragment } -> (
    let rel = Target.relative_path ~from_slug:current_slug ~to_slug:slug in
    match fragment with
    | Some a when String.trim a <> "" -> rel ^ "#" ^ String.trim a
    | _ -> rel)
  | Doc_ir.Same_page_anchor a -> "#" ^ normalize_fragment a
  | Doc_ir.External_url u -> u
  | Doc_ir.Unresolved s ->
    Target.relative_path ~from_slug:current_slug ~to_slug:s

let bold_re = Re.Perl.compile_pat "\\*\\*(\\S(?:[^\\n*]*?\\S)?)\\*\\*"
let bold_under_re = Re.Perl.compile_pat "\\b__(\\S(?:[^\\n_]*?\\S)?)__\\b"
let italic_re = Re.Perl.compile_pat "\\*(\\S(?:[^\\n*]*?\\S)?)\\*"
let italic_under_re = Re.Perl.compile_pat "\\b_(\\S(?:[^\\n_]*?\\S)?)_\\b"
let strike_re = Re.Perl.compile_pat "~~(\\S(?:[^\\n~]*?\\S)?)~~"

let protected_html_re =
  Re.Perl.compile_pat ~opts:[`Dotall]
    "(<pre>.*?</pre>|<code>.*?</code>|<[^>]+>|\\\\[*_~])"

let placeholder_re = Re.Perl.compile_pat "\000TAG([0-9]+)\000"

let mask_matches ~re ~transform s =
  let (_, saved_rev), parts =
    List.fold_left_map
      (fun (idx, saved) -> function
        | `Text t -> (idx, saved), t
        | `Delim g ->
          let restored = transform (Re.Group.get g 0) in
          (idx + 1, restored :: saved), Printf.sprintf "\000TAG%d\000" idx)
      (0, []) (Re.split_full re s)
  in
  String.concat "" parts, Array.of_list (List.rev saved_rev)

let unmask_matches saved s =
  if Array.length saved = 0 then s
  else
    Re.replace placeholder_re
      ~f:(fun g -> saved.(int_of_string (Re.Group.get g 1)))
      s

let apply_inline_emphasis html =
  let masked, saved =
    mask_matches ~re:protected_html_re
      ~transform:(fun raw ->
        if String.length raw = 2 && raw.[0] = '\\' then String.sub raw 1 1
        else raw)
      html
  in
  let with_bold =
    Re.replace bold_re
      ~f:(fun g -> Printf.sprintf "<strong>%s</strong>" (Re.Group.get g 1))
      masked
    |> Re.replace bold_under_re ~f:(fun g ->
        Printf.sprintf "<strong>%s</strong>" (Re.Group.get g 1))
  in
  let with_italic =
    Re.replace italic_re
      ~f:(fun g -> Printf.sprintf "<em>%s</em>" (Re.Group.get g 1))
      with_bold
    |> Re.replace italic_under_re ~f:(fun g ->
        Printf.sprintf "<em>%s</em>" (Re.Group.get g 1))
  in
  let with_strike =
    Re.replace strike_re
      ~f:(fun g -> Printf.sprintf "<del>%s</del>" (Re.Group.get g 1))
      with_italic
  in
  unmask_matches saved with_strike

let is_catala_lang_tag tag =
  let t = String.lowercase_ascii (String.trim tag) in
  t = "catala"
  || String.starts_with ~prefix:"catala-" t
  || String.starts_with ~prefix:"catala_" t

let highlight_code ~lang ~lang_tag code =
  if is_catala_lang_tag lang_tag then Catala_highlight.highlight ~lang code
  else escape_html code

let render_code_fence ~lang raw =
  let lines = String.split_on_char '\n' (String.trim raw) in
  match lines with
  | first :: rest ->
    let fence_info, lang_tag =
      match Md_scanner.fence_marker first with
      | Some { ch; len; info } -> Some (ch, len), info
      | None -> None, ""
    in
    let body_lines =
      match List.rev rest with
      | last :: rev_body -> (
        match fence_info, Md_scanner.fence_marker last with
        | Some (fch, flen), Some { ch; len; info = "" }
          when ch = fch && len >= flen ->
          List.rev rev_body
        | None, Some { info = ""; _ } -> List.rev rev_body
        | _ -> rest)
      | [] -> []
    in
    let code = String.concat "\n" body_lines in
    let cls =
      if lang_tag = "" then ""
      else Printf.sprintf " class=\"language-%s\"" (escape_html lang_tag)
    in
    Printf.sprintf "\n<pre><code%s>%s</code></pre>\n" cls
      (highlight_code ~lang ~lang_tag code)
  | [] -> Printf.sprintf "<code>%s</code>" (escape_html raw)

let is_hr_line s =
  let t = String.trim s in
  let count_marker ch =
    let n, ok =
      String.fold_left
        (fun (n, ok) c ->
          if c = ch then n + 1, ok
          else if c <> ' ' && c <> '\t' then n, false
          else n, ok)
        (0, true) t
    in
    ok && n >= 3
  in
  count_marker '-' || count_marker '*' || count_marker '_'

let parse_atx_heading line =
  let t = String.trim line in
  let len = String.length t in
  let rec count i = if i < len && t.[i] = '#' then count (i + 1) else i in
  let n = count 0 in
  if n >= 1 && n <= 6 && n < len && t.[n] = ' ' then
    Some (n, String.sub t (n + 1) (len - n - 1) |> String.trim)
  else None

let parse_ul_item line =
  let t = String.trim line in
  if String.starts_with ~prefix:"- " t || String.starts_with ~prefix:"* " t then
    Some (String.sub t 2 (String.length t - 2))
  else None

let ol_re = Re.Perl.compile_pat "^[0-9]+\\.\\s+(.*)$"

let parse_ol_item line =
  match Re.exec_opt ol_re (String.trim line) with
  | Some g -> Some (Re.Group.get g 1)
  | None -> None

let table_inline_protect_re =
  Re.Perl.compile_pat "(<code>.*?</code>|<a\\s[^>]*>.*?</a>)"

let unescape_pipes s =
  match String.split_on_char '\\' s with
  | [] -> ""
  | first :: rest ->
    let parts =
      first
      :: List.map
           (fun seg ->
             if String.starts_with ~prefix:"|" seg then seg else "\\" ^ seg)
           rest
    in
    String.concat "" parts

let split_table_row line =
  let masked, saved =
    mask_matches ~re:table_inline_protect_re ~transform:Fun.id line
  in
  match Md_scanner.split_pipe_cells masked with
  | None -> None
  | Some cells ->
    Some
      (List.map
         (fun s -> unescape_pipes (String.trim (unmask_matches saved s)))
         cells)

let is_table_sep cells =
  cells <> [] && List.for_all Md_scanner.is_separator_cell cells

let is_html_block_line trimmed =
  String.starts_with ~prefix:"<nav" trimmed
  || String.starts_with ~prefix:"</nav" trimmed
  || String.starts_with ~prefix:"<div" trimmed
  || String.starts_with ~prefix:"</div" trimmed
  || String.starts_with ~prefix:"<table" trimmed
  || String.starts_with ~prefix:"</table" trimmed

let render_prose_blocks ~seen_ids html_text =
  let lines = Array.of_list (String.split_on_char '\n' html_text) in
  let total = Array.length lines in
  let out = Buffer.create (String.length html_text + 64) in
  let rec loop i seen_ids =
    if i >= total then seen_ids
    else
      let line = lines.(i) in
      let trimmed = String.trim line in
      if trimmed = "" then loop (i + 1) seen_ids
      else if String.starts_with ~prefix:"<pre>" trimmed then
        let rec copy_pre j =
          if j >= total then j
          else (
            Buffer.add_string out lines.(j);
            Buffer.add_char out '\n';
            if String.ends_with ~suffix:"</pre>" (String.trim lines.(j)) then
              j + 1
            else copy_pre (j + 1))
        in
        loop (copy_pre i) seen_ids
      else if String.starts_with ~prefix:"<nav" trimmed then
        let rec copy_nav j =
          if j >= total then j
          else (
            Buffer.add_string out lines.(j);
            Buffer.add_char out '\n';
            if String.ends_with ~suffix:"</nav>" (String.trim lines.(j)) then
              j + 1
            else copy_nav (j + 1))
        in
        loop (copy_nav i) seen_ids
      else if is_html_block_line trimmed then (
        Buffer.add_string out line;
        Buffer.add_char out '\n';
        loop (i + 1) seen_ids)
      else if is_hr_line trimmed then (
        Buffer.add_string out "<hr>\n";
        loop (i + 1) seen_ids)
      else
        match parse_atx_heading line with
        | Some (lvl, htxt) ->
          let id, seen_ids = make_unique_id seen_ids (heading_id htxt) in
          Buffer.add_string out
            (Printf.sprintf "<h%d id=\"%s\">%s</h%d>\n" lvl id htxt lvl);
          loop (i + 1) seen_ids
        | None -> (
          match split_table_row line with
          | Some hdr when i + 1 < total -> (
            match split_table_row lines.(i + 1) with
            | Some sep when is_table_sep sep ->
              Buffer.add_string out "<table>\n<thead><tr>";
              List.iter
                (fun c ->
                  Buffer.add_string out (Printf.sprintf "<th>%s</th>" c))
                hdr;
              Buffer.add_string out "</tr></thead>\n<tbody>\n";
              let rec scan_rows j =
                if j >= total then j
                else
                  match split_table_row lines.(j) with
                  | None -> j
                  | Some cols ->
                    Buffer.add_string out "<tr>";
                    List.iter
                      (fun c ->
                        Buffer.add_string out (Printf.sprintf "<td>%s</td>" c))
                      cols;
                    Buffer.add_string out "</tr>\n";
                    scan_rows (j + 1)
              in
              let next_i = scan_rows (i + 2) in
              Buffer.add_string out "</tbody>\n</table>\n";
              loop next_i seen_ids
            | _ -> emit_paragraph i seen_ids)
          | _ -> (
            match parse_ul_item line with
            | Some _ ->
              Buffer.add_string out "<ul>\n";
              let rec scan_ul j =
                if j >= total then j
                else
                  match parse_ul_item lines.(j) with
                  | None -> j
                  | Some item ->
                    Buffer.add_string out (Printf.sprintf "<li>%s</li>\n" item);
                    scan_ul (j + 1)
              in
              let next_i = scan_ul i in
              Buffer.add_string out "</ul>\n";
              loop next_i seen_ids
            | None -> (
              match parse_ol_item line with
              | Some _ ->
                Buffer.add_string out "<ol>\n";
                let rec scan_ol j =
                  if j >= total then j
                  else
                    match parse_ol_item lines.(j) with
                    | None -> j
                    | Some item ->
                      Buffer.add_string out
                        (Printf.sprintf "<li>%s</li>\n" item);
                      scan_ol (j + 1)
                in
                let next_i = scan_ol i in
                Buffer.add_string out "</ol>\n";
                loop next_i seen_ids
              | None ->
                if
                  String.starts_with ~prefix:"&gt; " trimmed || trimmed = "&gt;"
                then (
                  let bq = Buffer.create 64 in
                  let rec scan_bq j =
                    if j >= total then j
                    else
                      let t = String.trim lines.(j) in
                      if String.starts_with ~prefix:"&gt; " t then (
                        Buffer.add_string bq
                          (String.sub t 5 (String.length t - 5));
                        Buffer.add_char bq '\n';
                        scan_bq (j + 1))
                      else if t = "&gt;" then (
                        Buffer.add_char bq '\n';
                        scan_bq (j + 1))
                      else j
                  in
                  let next_i = scan_bq i in
                  Buffer.add_string out
                    (Printf.sprintf "<blockquote>%s</blockquote>\n"
                       (String.trim (Buffer.contents bq)));
                  loop next_i seen_ids)
                else emit_paragraph i seen_ids)))
  and emit_paragraph start seen_ids =
    let buf = Buffer.create 64 in
    let rec scan j =
      if j >= total then j
      else
        let l = lines.(j) in
        let t = String.trim l in
        let starts_table () =
          match split_table_row l with
          | Some _ when j + 1 < total -> (
            match split_table_row lines.(j + 1) with
            | Some sep -> is_table_sep sep
            | None -> false)
          | _ -> false
        in
        if
          t = ""
          || is_hr_line t
          || String.starts_with ~prefix:"<pre>" t
          || is_html_block_line t
          || String.starts_with ~prefix:"&gt; " t
          || t = "&gt;"
          || Option.is_some (parse_atx_heading l)
          || Option.is_some (parse_ul_item l)
          || Option.is_some (parse_ol_item l)
          || starts_table ()
        then j
        else (
          if Buffer.length buf > 0 then Buffer.add_char buf '\n';
          Buffer.add_string buf l;
          scan (j + 1))
    in
    let next_i = scan start in
    let body = String.trim (Buffer.contents buf) in
    if body <> "" then Buffer.add_string out (Printf.sprintf "<p>%s</p>\n" body);
    loop next_i seen_ids
  in
  let seen_ids = loop 0 seen_ids in
  Buffer.contents out, seen_ids

let rec render_inline ~lang ~current_slug ~toc_html = function
  | Doc_ir.Text s -> escape_prose_html s
  | Doc_ir.Code_span s -> Printf.sprintf "<code>%s</code>" (escape_html s)
  | Doc_ir.Code_fence s -> render_code_fence ~lang s
  | Doc_ir.Link { target; label; is_embed } -> (
    let default_label = Doc_ir.default_link_label target in
    match target with
    | Doc_ir.Internal_asset { slug; _ }
      when is_embed
           && List.mem
                (File.extension slug |> String.lowercase_ascii)
                Index.image_exts ->
      let src = Target.relative_path ~from_slug:current_slug ~to_slug:slug in
      let alt_html =
        match label with
        | [] -> escape_html (File.basename slug)
        | inlines ->
          let s = render_inlines ~lang ~current_slug ~toc_html inlines in
          if String.trim s = "" then escape_html (File.basename slug)
          else strip_html_tags s
      in
      Printf.sprintf "<img src=\"%s\" alt=\"%s\">" (escape_html src) alt_html
    | _ ->
      let href = link_href ~current_slug target in
      let label_html =
        match label with
        | [] -> escape_html default_label
        | inlines ->
          let rendered = render_inlines ~lang ~current_slug ~toc_html inlines in
          if String.trim rendered = "" then escape_html default_label
          else rendered
      in
      Printf.sprintf "<a href=\"%s\">%s</a>" (escape_html href) label_html)
  | Doc_ir.Image { target_slug; alt; title; is_icon } ->
    let src =
      Target.relative_path ~from_slug:current_slug ~to_slug:target_slug
    in
    let class_attr = if is_icon then " class=\"inline-icon\"" else "" in
    let title_attr =
      match title with
      | Some t when String.trim t <> "" ->
        Printf.sprintf " title=\"%s\"" (escape_html (String.trim t))
      | _ -> ""
    in
    Printf.sprintf "<img%s src=\"%s\" alt=\"%s\"%s>" class_attr
      (escape_html src) (escape_html alt) title_attr
  | Doc_ir.Abbr { term; definition; is_code } ->
    let def = escape_html definition in
    if is_code then
      Printf.sprintf "<abbr title=\"%s\"><code>%s</code></abbr>" def
        (escape_html term)
    else Printf.sprintf "<abbr title=\"%s\">%s</abbr>" def (escape_html term)
  | Doc_ir.Toc -> toc_html

and render_inlines ~lang ~current_slug ~toc_html inlines =
  inlines
  |> List.map (render_inline ~lang ~current_slug ~toc_html)
  |> String.concat ""
  |> apply_inline_emphasis

let render_html_table ~headers ~rows =
  let ths =
    headers
    |> List.map (fun h -> Printf.sprintf "<th>%s</th>" (escape_html h))
    |> String.concat ""
  in
  let trs =
    rows
    |> List.map (fun cols ->
        let tds =
          cols
          |> List.map (fun c -> Printf.sprintf "<td>%s</td>" c)
          |> String.concat ""
        in
        Printf.sprintf "<tr>%s</tr>" tds)
    |> String.concat "\n"
  in
  Printf.sprintf
    "<table>\n<thead><tr>%s</tr></thead>\n<tbody>\n%s\n</tbody>\n</table>\n" ths
    trs

let svg_icon path =
  Printf.sprintf
    "<svg class=\"admonition-svg\" viewBox=\"0 0 16 16\" width=\"16\" \
     height=\"16\" fill=\"currentColor\" aria-hidden=\"true\">%s</svg>"
    path

let default_admonition_svg = function
  | "info" ->
    svg_icon
      "<path d=\"M8 1.5a6.5 6.5 0 1 0 0 13 6.5 6.5 0 0 0 0-13ZM0 8a8 8 0 1 1 \
       16 0A8 8 0 0 1 0 8Zm8-3.5a1 1 0 1 1 0 2 1 1 0 0 1 0-2ZM7.25 \
       7.5h1.5v4h-1.5v-4Z\"/>"
  | "abstract" ->
    svg_icon
      "<path d=\"M2 2.5A1.5 1.5 0 0 1 3.5 1h9A1.5 1.5 0 0 1 14 2.5v11a1.5 1.5 \
       0 0 1-1.5 1.5h-9A1.5 1.5 0 0 1 2 13.5v-11Zm1.5 0v11h9v-11h-9ZM5 \
       4.75h6v1.5H5v-1.5Zm0 3h6v1.5H5v-1.5Zm0 3h4v1.5H5v-1.5Z\"/>"
  | "tip" ->
    svg_icon
      "<path d=\"M8 1.5c-2.36 0-4.25 1.88-4.25 4.2 0 1.44.71 2.71 1.8 \
       3.47.46.32.7.77.7 1.33v.75h3.5v-.75c0-.56.24-1.01.7-1.33 1.09-.76 \
       1.8-2.03 1.8-3.47 0-2.32-1.89-4.2-4.25-4.2ZM6.25 12.75h3.5v.75a1.75 \
       1.75 0 0 1-3.5 0v-.75Z\"/>"
  | "success" ->
    svg_icon
      "<path d=\"M8 1.5a6.5 6.5 0 1 0 0 13 6.5 6.5 0 0 0 0-13ZM0 8a8 8 0 1 1 \
       16 0A8 8 0 0 1 0 8Zm11.78-2.28-4.5 4.5a.75.75 0 0 1-1.06 0l-2-2a.75.75 \
       0 0 1 1.06-1.06l1.47 1.47 3.97-3.97a.75.75 0 1 1 1.06 1.06Z\"/>"
  | "question" ->
    svg_icon
      "<path d=\"M8 1.5a6.5 6.5 0 1 0 0 13 6.5 6.5 0 0 0 0-13ZM0 8a8 8 0 1 1 \
       16 0A8 8 0 0 1 0 8Zm8-3.75a2.25 2.25 0 0 0-2.18 1.7.75.75 0 1 0 \
       1.45.38.75.75 0 1 1 .73.92.75.75 0 0 0-.75.75v1a.75.75 0 0 0 1.5 \
       0v-.36A2.25 2.25 0 0 0 8 4.25ZM8 10.5a1 1 0 1 0 0 2 1 1 0 0 0 0-2Z\"/>"
  | "warning" ->
    svg_icon
      "<path d=\"M6.46 1.62a1.75 1.75 0 0 1 3.08 0l5.65 10.35A1.75 1.75 0 0 1 \
       13.65 14.5H2.35a1.75 1.75 0 0 1-1.54-2.53L6.46 1.62ZM8 5.25a.75.75 0 0 \
       0-.75.75v3a.75.75 0 0 0 1.5 0V6A.75.75 0 0 0 8 5.25ZM8 10.5a1 1 0 1 0 0 \
       2 1 1 0 0 0 0-2Z\"/>"
  | "failure" ->
    svg_icon
      "<path d=\"M8 1.5a6.5 6.5 0 1 0 0 13 6.5 6.5 0 0 0 0-13ZM0 8a8 8 0 1 1 \
       16 0A8 8 0 0 1 0 8Zm5.22-2.78a.75.75 0 0 0 0 1.06L6.94 8 5.22 \
       9.72a.75.75 0 1 0 1.06 1.06L8 9.06l1.72 1.72a.75.75 0 1 0 \
       1.06-1.06L9.06 8l1.72-1.72a.75.75 0 0 0-1.06-1.06L8 6.94 6.28 \
       5.22a.75.75 0 0 0-1.06 0Z\"/>"
  | "danger" ->
    svg_icon
      "<path d=\"M9.58 1.09a.75.75 0 0 1 .37.86L8.8 6.25h3.7a.75.75 0 0 1 .6 \
       1.2l-5.75 7.5a.75.75 0 0 1-1.3-.65l1.15-4.55H3.5a.75.75 0 0 \
       1-.6-1.2l5.75-7.25a.75.75 0 0 1 .93-.21Z\"/>"
  | "bug" ->
    svg_icon
      "<path d=\"M6.06 1.66a.75.75 0 0 1 .99.38l.45 1h1l.45-1a.75.75 0 1 1 \
       1.37.62l-.38.84A4 4 0 0 1 12 7v.5h1.75a.75.75 0 0 1 0 1.5H12v.75c0 \
       .45-.08.88-.22 1.28l1.48.99a.75.75 0 1 1-.83 1.25l-1.36-.91A4 4 0 0 1 \
       4.93 12.36l-1.36.91a.75.75 0 1 1-.83-1.25l1.48-.99A3.98 3.98 0 0 1 4 \
       9.75V9H2.25a.75.75 0 0 1 0-1.5H4V7a4 4 0 0 1 2.06-3.5l-.38-.84a.75.75 0 \
       0 1 .38-1Z\"/>"
  | "example" ->
    svg_icon
      "<path d=\"M4.72 3.22a.75.75 0 0 1 0 1.06L2.06 7l2.66 2.72a.75.75 0 1 1 \
       -1.06 1.06L.47 7.53a.75.75 0 0 1 0-1.06l3.19-3.25a.75.75 0 0 1 1.06 \
       0Zm6.56 0a.75.75 0 0 1 1.06 0l3.19 3.25a.75.75 0 0 1 0 1.06l-3.19 \
       3.25a.75.75 0 1 1-1.06-1.06L13.94 7l-2.66-2.72a.75.75 0 0 1 \
       0-1.06ZM9.44 2.28a.75.75 0 0 1 .53.92l-2.5 9.5a.75.75 0 1 \
       1-1.45-.38l2.5-9.5a.75.75 0 0 1 .92-.54Z\"/>"
  | "quote" ->
    svg_icon
      "<path d=\"M3.25 4A2.25 2.25 0 0 0 1 6.25v2.5A2.25 2.25 0 0 0 3.25 \
       11h1.5v.5a1.5 1.5 0 0 1-1.5 1.5.75.75 0 0 0 0 1.5 3 3 0 0 0 \
       3-3V6.25A2.25 2.25 0 0 0 4 4h-.75Zm8 0A2.25 2.25 0 0 0 9 6.25v2.5A2.25 \
       2.25 0 0 0 11.25 11h1.5v.5a1.5 1.5 0 0 1-1.5 1.5.75.75 0 0 0 0 1.5 3 3 \
       0 0 0 3-3V6.25A2.25 2.25 0 0 0 12 4h-.75Z\"/>"
  | _ ->
    svg_icon
      "<path d=\"M11.01 1.43a1.75 1.75 0 0 1 2.47 0l1.09 1.09a1.75 1.75 0 0 1 \
       0 2.47l-8.22 8.22a1.75 1.75 0 0 1-.82.46l-3.17.79a.75.75 0 0 \
       1-.91-.91l.79-3.17c.08-.31.24-.6.46-.82l8.31-8.13Zm1.41 1.06a.25.25 0 0 \
       0-.35 0l-8.3 8.13a.25.25 0 0 0-.07.12l-.55 2.21 2.21-.55a.25.25 0 0 0 \
       .12-.07l8.22-8.22a.25.25 0 0 0 0-.35l-1.28-1.27Z\"/>"

let render_admonition_box ~icons ~kind ~adm_type ~title ~body_html =
  let cls = escape_html (String.lowercase_ascii adm_type) in
  let icon_prefix =
    match String.Map.find_opt (I18n.casefold adm_type) icons with
    | Some ic when String.trim ic <> "" ->
      Printf.sprintf "<span class=\"admonition-icon\">%s</span> "
        (escape_html (String.trim ic))
    | Some _ -> ""
    | None ->
      Printf.sprintf "<span class=\"admonition-icon\">%s</span> "
        (default_admonition_svg (String.lowercase_ascii adm_type))
  in
  let full_title = icon_prefix ^ escape_html title in
  match kind with
  | `Note ->
    Printf.sprintf
      "<div class=\"admonition admonition-%s\">\n\
       <p class=\"admonition-title\">%s</p>\n\
       %s</div>\n"
      cls full_title body_html
  | `Collapsible ->
    Printf.sprintf
      "<details class=\"admonition admonition-%s\">\n\
       <summary class=\"admonition-title\">%s</summary>\n\
       %s</details>\n"
      cls full_title body_html
  | `Open_collapsible ->
    Printf.sprintf
      "<details open class=\"admonition admonition-%s\">\n\
       <summary class=\"admonition-title\">%s</summary>\n\
       %s</details>\n"
      cls full_title body_html

let render_include_card ~label ~content_html =
  Printf.sprintf
    "<div class=\"include-card\"><span class=\"include-label\">%s</span>%s</div>\n"
    (escape_html label) content_html

type annotated_block =
  | A_heading of int * string * string
  | A_admonition of {
      kind : Doc_ir.admonition_kind;
      adm_type : string;
      title : string;
      body : annotated_block list;
    }
  | A_other of Doc_ir.block

let annotate_headings (blocks : Doc_ir.block list) =
  let rec go ~top_level state blocks =
    List.fold_left_map
      (fun (seen_ids, toc_rev) -> function
        | Doc_ir.Heading { level; title } ->
          let id, seen_ids = make_unique_id seen_ids (heading_id title) in
          let toc_rev =
            if top_level then (level, id, title) :: toc_rev else toc_rev
          in
          (seen_ids, toc_rev), A_heading (level, id, title)
        | Doc_ir.Admonition { kind; adm_type; title; body } ->
          let state, body = go ~top_level:false (seen_ids, toc_rev) body in
          state, A_admonition { kind; adm_type; title; body }
        | other -> (seen_ids, toc_rev), A_other other)
      state blocks
  in
  let (seen_ids, toc_rev), annotated =
    go ~top_level:true (String.Map.empty, []) blocks
  in
  let headings = List.rev toc_rev in
  let toc_html =
    if headings = [] then ""
    else
      let items =
        headings
        |> List.map (fun (_, id, t) ->
            Printf.sprintf "<li><a href=\"#%s\">%s</a></li>" id (escape_html t))
        |> String.concat "\n"
      in
      Printf.sprintf "<nav class=\"toc\">\n<ul>\n%s\n</ul>\n</nav>\n" items
  in
  annotated, toc_html, seen_ids

let rec render_blocks
    ~i18n
    ~seen_ids
    ~lang
    ~icons
    ~current_slug
    ~toc_html
    ~sep
    blocks =
  let seen_ids, parts =
    List.fold_left_map
      (fun seen_ids b ->
        let html, seen_ids =
          render_block ~i18n ~seen_ids ~lang ~icons ~current_slug ~toc_html b
        in
        seen_ids, html)
      seen_ids blocks
  in
  String.concat sep parts, seen_ids

and render_block ~i18n ~seen_ids ~lang ~icons ~current_slug ~toc_html = function
  | A_heading (level, id, title) ->
    let lvl = max 1 (min 6 level) in
    ( Printf.sprintf "<h%d id=\"%s\">%s</h%d>\n" lvl id (escape_html title) lvl,
      seen_ids )
  | A_admonition { kind; adm_type; title; body } ->
    let body_html, seen_ids =
      render_blocks ~i18n ~seen_ids ~lang ~icons ~current_slug ~toc_html ~sep:""
        body
    in
    render_admonition_box ~icons ~kind ~adm_type ~title ~body_html, seen_ids
  | A_other (Doc_ir.Heading { level; title }) ->
    let lvl = max 1 (min 6 level) in
    let id, seen_ids = make_unique_id seen_ids (heading_id title) in
    ( Printf.sprintf "<h%d id=\"%s\">%s</h%d>\n" lvl id (escape_html title) lvl,
      seen_ids )
  | A_other (Doc_ir.Admonition { kind; adm_type; title; body }) ->
    let body_html, seen_ids =
      render_blocks ~i18n ~seen_ids ~lang ~icons ~current_slug ~toc_html ~sep:""
        (List.map (fun b -> A_other b) body)
    in
    render_admonition_box ~icons ~kind ~adm_type ~title ~body_html, seen_ids
  | A_other (Doc_ir.Prose inlines) ->
    let html = render_inlines ~lang ~current_slug ~toc_html inlines in
    render_prose_blocks ~seen_ids html
  | A_other (Doc_ir.Code_block { is_metadata; code }) ->
    let lang_tag = if is_metadata then "catala-metadata" else "catala" in
    let summary =
      if is_metadata then I18n.catala_metadata_summary ~cfg:i18n lang
      else I18n.catala_code_summary ~cfg:i18n lang
    in
    ( Printf.sprintf
        "<details open>\n\
         <summary><strong>%s</strong></summary>\n\
         <pre><code class=\"language-%s\">%s</code></pre>\n\
         </details>\n"
        (escape_html summary) (escape_html lang_tag)
        (highlight_code ~lang ~lang_tag code),
      seen_ids )
  | A_other (Doc_ir.Include (Doc_ir.Catala_include { target_slug; label })) ->
    let href =
      link_href ~current_slug
        (Doc_ir.Internal_page { slug = target_slug; anchor = None })
    in
    let content_html =
      Printf.sprintf "<a href=\"%s\">%s</a>" (escape_html href)
        (escape_html label)
    in
    ( render_include_card
        ~label:(I18n.inclusion_label ~cfg:i18n lang)
        ~content_html,
      seen_ids )
  | A_other
      (Doc_ir.Include (Doc_ir.Pdf_include { target_slug; filename; page })) ->
    let page_suffix =
      Option.fold ~none:""
        ~some:(fun p -> " " ^ I18n.pdf_page_label lang ~page:p)
        page
    in
    let content_html =
      match target_slug with
      | Some slug ->
        let fragment = Option.map (Printf.sprintf "page=%d") page in
        let href =
          link_href ~current_slug (Doc_ir.Internal_asset { slug; fragment })
        in
        Printf.sprintf "<a href=\"%s\">%s</a>" (escape_html href)
          (escape_html (filename ^ page_suffix))
      | None ->
        Printf.sprintf "<code>%s</code>%s" (escape_html filename)
          (escape_html page_suffix)
    in
    ( render_include_card
        ~label:(I18n.pdf_document_label ~cfg:i18n lang)
        ~content_html,
      seen_ids )
  | A_other (Doc_ir.Include (Doc_ir.Legislative_ref { text; is_url })) ->
    let content_html =
      if is_url then
        Printf.sprintf "<a href=\"%s\">%s</a>" (escape_html text)
          (escape_html text)
      else escape_html text
    in
    ( render_include_card
        ~label:(I18n.legislative_ref_label ~cfg:i18n lang)
        ~content_html,
      seen_ids )
  | A_other (Doc_ir.Glossary_table entries) ->
    let headers =
      [
        I18n.glossary_col_term ~cfg:i18n lang;
        I18n.glossary_col_definition ~cfg:i18n lang;
      ]
    in
    let rows =
      List.map
        (fun (term, def) ->
          [
            Printf.sprintf "<strong>%s</strong>" (escape_html term);
            escape_html def;
          ])
        entries
    in
    render_html_table ~headers ~rows, seen_ids

let status_class = I18n.status_kind_to_string
let template_var_re = Re.Perl.compile_pat "\\{\\{([a-zA-Z0-9_]+)\\}\\}"

let render_template ~vars tmpl =
  Re.replace template_var_re
    ~f:(fun g ->
      let key = Re.Group.get g 1 in
      match List.assoc_opt key vars with
      | Some v -> v
      | None -> Re.Group.get g 0)
    tmpl

let full_stylesheet ~(ctx : Target.context) =
  let base = String.trim Html_assets.stylesheet in
  match ctx.custom_css with
  | None -> base
  | Some extra -> base ^ "\n/* Custom CSS */\n" ^ extra

let rel_root_prefix rel_path =
  let parts =
    String.split_on_char '/' (Index.normalize_slashes rel_path)
    |> List.filter (fun s -> s <> "" && s <> ".")
  in
  let depth = max 0 (List.length parts - 1) in
  String.concat "" (List.init depth (fun _ -> "../"))

let search_widget_html ~i18n ~lang ~rel_root =
  Printf.sprintf
    "<div class=\"search-box\" data-root=\"%s\">\n\
     <input id=\"catala-doc-search\" type=\"search\" placeholder=\"%s\" \
     autocomplete=\"off\">\n\
     <ul id=\"catala-doc-search-results\" class=\"search-results\"></ul>\n\
     </div>\n"
    (escape_html rel_root)
    (escape_html (I18n.html_search_placeholder ~cfg:i18n lang))

let render_breadcrumbs ~i18n ~lang ~rel_root ~current_path ~page_title =
  let home =
    Printf.sprintf "<a href=\"%sindex.html\">%s</a>" (escape_html rel_root)
      (escape_html (I18n.html_index_crumb ~cfg:i18n lang))
  in
  if current_path = "index.html" then
    Printf.sprintf
      "<nav class=\"breadcrumbs\" aria-label=\"Breadcrumb\">%s</nav>" home
  else
    let parts =
      String.split_on_char '/' (Index.normalize_slashes current_path)
      |> List.filter (fun s -> s <> "" && s <> ".")
    in
    let dir_parts, filename =
      match List.rev parts with
      | f :: rev_dirs -> List.rev rev_dirs, f
      | [] -> [], ""
    in
    let depth = List.length dir_parts in
    let linked_dirs =
      if String.lowercase_ascii filename = "index.html" && depth > 0 then
        match List.rev dir_parts with
        | _ :: rev_parents -> List.rev rev_parents
        | [] -> []
      else dir_parts
    in
    let dir_crumbs =
      List.mapi
        (fun i d ->
          let ups =
            String.concat "" (List.init (depth - 1 - i) (fun _ -> "../"))
          in
          Printf.sprintf "<a href=\"%sindex.html\">%s</a>" (escape_html ups)
            (escape_html d))
        linked_dirs
    in
    let crumbs =
      (home :: dir_crumbs)
      @ [Printf.sprintf "<strong>%s</strong>" (escape_html page_title)]
    in
    Printf.sprintf
      "<nav class=\"breadcrumbs\" aria-label=\"Breadcrumb\">%s</nav>"
      (String.concat "<span class=\"sep\">/</span>" crumbs)

let render_site_script ~i18n ~lang =
  let no_results = Metadata_json.jstr (I18n.html_no_results ~cfg:i18n lang) in
  render_template
    ~vars:["no_results", no_results]
    (String.trim Html_assets.site_script)

let write_search_index ~out_dir ~(pages : Target.page_info list) =
  let sorted =
    List.sort
      (fun (a : Target.page_info) (b : Target.page_info) ->
        String.compare a.rel_path b.rel_path)
      pages
  in
  let json : Yojson.Basic.t =
    `List
      (List.map
         (fun (p : Target.page_info) ->
           `Assoc
             [
               "title", `String p.title;
               "path", `String p.rel_path;
               "headings", `List (List.map (fun s -> `String s) p.headings);
               "excerpt", `String p.excerpt;
             ])
         sorted)
  in
  let content =
    "window.CATALA_DOC_SEARCH_INDEX = " ^ Yojson.Basic.to_string json ^ ";\n"
  in
  let dest = File.(out_dir / "search-index.js") in
  File.ensure_dir out_dir;
  File.with_out_channel ~bin:false dest (fun oc -> output_string oc content);
  "search-index.js"

let render_page_shell ~ctx ~lang ~page_title ~rel_root ~current_path ~main_html
    =
  let i18n = ctx.Target.i18n in
  let site_lang = ctx.Target.lang in
  let vars =
    [
      "lang", I18n.to_string lang;
      "title", escape_html page_title;
      "styles", full_stylesheet ~ctx;
      ( "breadcrumbs",
        render_breadcrumbs ~i18n ~lang:site_lang ~rel_root ~current_path
          ~page_title );
      "rel_root", escape_html rel_root;
      "current_path", escape_html current_path;
      "search", search_widget_html ~i18n ~lang:site_lang ~rel_root;
      "main", main_html;
      "script", render_site_script ~i18n ~lang:site_lang;
    ]
  in
  render_template ~vars (String.trim Html_assets.page_template) ^ "\n"

let emit ~(ctx : Target.context) (doc : Doc_ir.document) =
  let lang = doc.lang in
  let i18n = ctx.Target.i18n in
  let page_title =
    Option.value doc.title ~default:(File.basename doc.current_slug)
  in
  let title_html =
    match doc.title with
    | Some t -> Printf.sprintf "<h1>%s</h1>\n" (escape_html t)
    | None -> ""
  in
  let normalize_css_color c =
    let s = String.trim c in
    let is_hex_digit ch =
      (ch >= '0' && ch <= '9')
      || (ch >= 'a' && ch <= 'f')
      || (ch >= 'A' && ch <= 'F')
    in
    let len = String.length s in
    if (len = 3 || len = 6) && String.for_all is_hex_digit s then "#" ^ s else s
  in
  let badge_html =
    match doc.status with
    | None -> ""
    | Some { key; label; kind } ->
      let style_attr =
        match I18n.status_color ~cfg:ctx.i18n kind with
        | Some c ->
          Printf.sprintf
            " style=\"background: %s; color: #fff; border-color: transparent\""
            (escape_html (normalize_css_color c))
        | None -> ""
      in
      Printf.sprintf
        "<div class=\"badge badge-%s\"><span \
         class=\"badge-key\">%s</span><span \
         class=\"badge-val\"%s>%s</span></div>\n"
        (status_class kind) (escape_html key) style_attr (escape_html label)
  in
  let usages_html =
    if doc.usages = [] then ""
    else
      let items =
        doc.usages
        |> List.map (fun (u : Doc_ir.usage) ->
            let mod_html =
              match u.target_slug with
              | Some slug ->
                let href =
                  link_href ~current_slug:doc.current_slug
                    (Doc_ir.Internal_page { slug; anchor = None })
                in
                Printf.sprintf "<a href=\"%s\">%s</a>" (escape_html href)
                  (escape_html u.module_name)
              | None ->
                Printf.sprintf "<code>%s</code>" (escape_html u.module_name)
            in
            match u.alias with
            | Some al ->
              Printf.sprintf "<li>%s <em>(%s <code>%s</code>)</em></li>"
                mod_html
                (escape_html (I18n.alias_word lang))
                (escape_html al)
            | None -> Printf.sprintf "<li>%s</li>" mod_html)
        |> String.concat "\n"
      in
      Printf.sprintf
        "<details class=\"imports\">\n\
         <summary><strong>%s</strong></summary>\n\
         <ul>\n\
         %s\n\
         </ul>\n\
         </details>\n"
        (escape_html
           (I18n.imports_summary ~cfg:i18n lang ~count:(List.length doc.usages)))
        items
  in
  let annotated_blocks, toc_html, seen_ids = annotate_headings doc.blocks in
  let body_html, _ =
    render_blocks ~i18n ~seen_ids ~lang ~icons:ctx.Target.admonition_icons
      ~current_slug:doc.current_slug ~toc_html ~sep:"\n" annotated_blocks
  in
  let backlinks_html =
    match doc.backlinks with
    | [] -> ""
    | links ->
      let items =
        links
        |> List.map (fun ({ slug; title } : Doc_ir.backlink) ->
            let href =
              link_href ~current_slug:doc.current_slug
                (Doc_ir.Internal_page { slug; anchor = None })
            in
            Printf.sprintf "<li><a href=\"%s\">%s</a></li>" (escape_html href)
              (escape_html title))
        |> String.concat "\n"
      in
      Printf.sprintf
        "<details>\n\
         <summary><strong>%s</strong></summary>\n\
         <ul>\n\
         %s\n\
         </ul>\n\
         </details>\n"
        (escape_html
           (I18n.backlinks_summary ~cfg:i18n lang ~count:(List.length links)))
        items
  in
  let source_link_html =
    match Target.source_blob_url ~ctx ~rel_src_path:doc.rel_src_path with
    | Some href ->
      Printf.sprintf "<a href=\"%s\"><code>%s</code></a>" (escape_html href)
        (escape_html doc.rel_src_path)
    | None -> Printf.sprintf "<code>%s</code>" (escape_html doc.rel_src_path)
  in
  let source_html =
    match doc.git_info with
    | Some (info : Index.git_info) ->
      Printf.sprintf "<p><strong>%s</strong> %s <em>(%s)</em></p>\n"
        (escape_html (I18n.source_file_label ~cfg:i18n lang))
        source_link_html
        (I18n.last_updated lang ~date:(escape_html info.date)
           ~author:
             (Printf.sprintf "<strong>%s</strong>" (escape_html info.author))
           ~hash:(Printf.sprintf "<code>%s</code>" (escape_html info.hash)))
    | None ->
      Printf.sprintf "<p><strong>%s</strong> %s</p>\n"
        (escape_html (I18n.source_file_label ~cfg:i18n lang))
        source_link_html
  in
  let current_path = Index.strip_leading_slash doc.current_slug ^ ".html" in
  let rel_root = rel_root_prefix current_path in
  let main_html =
    title_html
    ^ badge_html
    ^ usages_html
    ^ body_html
    ^ "<footer>\n"
    ^ backlinks_html
    ^ source_html
    ^ "</footer>\n"
  in
  render_page_shell ~ctx ~lang ~page_title ~rel_root ~current_path ~main_html

let collect_directories (pages : Target.page_info list) =
  List.fold_left
    (fun dirs (p : Target.page_info) ->
      let parts =
        String.split_on_char '/' (Index.normalize_slashes p.rel_path)
        |> List.filter (fun s -> s <> "" && s <> ".")
      in
      let dir_parts =
        match List.rev parts with
        | _ :: rev_dirs -> List.rev rev_dirs
        | [] -> []
      in
      snd
        (List.fold_left
           (fun (prefix, dirs) seg ->
             let next = if prefix = "" then seg else prefix ^ "/" ^ seg in
             next, String.Set.add next dirs)
           ("", dirs) dir_parts))
    (String.Set.singleton "") pages
  |> String.Set.elements

let write_dir_index ~ctx ~out_dir ~all_dirs ~pages dir =
  let lang = ctx.Target.lang in
  let i18n = ctx.Target.i18n in
  let index_rel = if dir = "" then "index.html" else dir ^ "/index.html" in
  let child_dirs =
    all_dirs
    |> List.filter_map (fun d ->
        if d = "" || d = dir then None
        else if dir = "" then
          if not (String.contains d '/') then Some d else None
        else
          let prefix = dir ^ "/" in
          if String.starts_with ~prefix d then
            let rest =
              String.sub d (String.length prefix)
                (String.length d - String.length prefix)
            in
            if not (String.contains rest '/') then Some rest else None
          else None)
    |> List.sort String.compare
  in
  let child_pages =
    pages
    |> List.filter (fun (p : Target.page_info) ->
        let norm = Index.normalize_slashes p.rel_path in
        let p_dir =
          let d = File.dirname norm in
          if d = "." then "" else d
        in
        p_dir = dir
        && String.lowercase_ascii (File.basename norm) <> "index.html")
    |> List.sort (fun (a : Target.page_info) (b : Target.page_info) ->
        String.compare a.rel_path b.rel_path)
  in
  let dir_items =
    List.map
      (fun sub ->
        Printf.sprintf
          "<li><a href=\"%s/index.html\"><strong>%s/</strong></a></li>"
          (escape_html sub) (escape_html sub))
      child_dirs
  in
  let page_items =
    List.map
      (fun (p : Target.page_info) ->
        let base = File.basename p.rel_path in
        Printf.sprintf "<li><a href=\"%s\">%s</a> <code>%s</code></li>"
          (escape_html base) (escape_html p.title) (escape_html base))
      child_pages
  in
  let page_title =
    if dir = "" then I18n.html_doc_index_title ~cfg:i18n lang
    else File.basename dir
  in
  let main_html =
    Printf.sprintf "<h1>%s</h1>\n<ul>\n%s\n</ul>\n" (escape_html page_title)
      (String.concat "\n" (dir_items @ page_items))
  in
  let content =
    render_page_shell ~ctx ~lang ~page_title
      ~rel_root:(rel_root_prefix index_rel)
      ~current_path:index_rel ~main_html
  in
  let dest = File.(out_dir / index_rel) in
  File.ensure_dir (File.dirname dest);
  File.with_out_channel ~bin:false dest (fun oc -> output_string oc content);
  index_rel

let finalize ~ctx ~out_dir ~(pages : Target.page_info list) =
  let search_file = write_search_index ~out_dir ~pages in
  let user_paths =
    List.map
      (fun (p : Target.page_info) ->
        String.lowercase_ascii (Index.normalize_slashes p.rel_path))
      pages
    |> String.Set.of_list
  in
  let all_dirs = collect_directories pages in
  let dir_indexes =
    List.filter_map
      (fun dir ->
        let index_rel =
          if dir = "" then "index.html" else dir ^ "/index.html"
        in
        if String.Set.mem (String.lowercase_ascii index_rel) user_paths then
          None
        else Some (write_dir_index ~ctx ~out_dir ~all_dirs ~pages dir))
      all_dirs
  in
  search_file :: dir_indexes
