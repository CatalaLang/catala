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

type options = {
  default_lang : I18n.lang;
  i18n : I18n.t;
  tooltip_icons : (string * string) list;
  glossary_file : string option;
}

let inline_tooltip_re =
  Re.Perl.compile_pat ~opts:[`Dotall]
    ":([^\\s:\\[\\]\\n]+)(?:\\[([^\\]]*)\\])?:"

let html_tag_re = Re.Perl.compile_pat "(<[^>]+>)"

let count_newlines_in s =
  String.fold_left (fun n c -> if c = '\n' then n + 1 else n) 0 s

let rec drop_blank_lines n = function
  | line :: rest when String.trim line = "" -> drop_blank_lines (n + 1) rest
  | rest -> String.concat "\n" rest, n

let is_yaml_key s =
  let len = String.length s in
  len > 0
  && String.for_all
       (function
         | 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '_' | '-' -> true | _ -> false)
       s

let is_yaml_frontmatter_line line =
  let trimmed = String.trim line in
  trimmed = ""
  || String.starts_with ~prefix:"#" trimmed
  || String.starts_with ~prefix:"-" trimmed
  || (String.length line > 0 && (line.[0] = ' ' || line.[0] = '\t'))
  ||
  match String.index_opt line ':' with
  | Some idx -> is_yaml_key (String.sub line 0 idx |> String.trim)
  | None -> false

let unquote_yaml v =
  let l = String.length v in
  if
    l >= 2
    && ((v.[0] = '"' && v.[l - 1] = '"') || (v.[0] = '\'' && v.[l - 1] = '\''))
  then String.sub v 1 (l - 2)
  else v

let parse_yaml_entry line =
  match String.index_opt line ':' with
  | None -> None
  | Some idx ->
    let raw_k = String.sub line 0 idx |> String.trim in
    if not (is_yaml_key raw_k) then None
    else
      let k = String.lowercase_ascii raw_k in
      let v =
        String.sub line (idx + 1) (String.length line - idx - 1)
        |> String.trim
        |> unquote_yaml
      in
      Some (k, v)

let extract_frontmatter content =
  let fallback = [], content, 1 in
  if not (String.starts_with ~prefix:"---" content) then fallback
  else
    match String.split_on_char '\n' content with
    | first :: rest when String.trim first = "---" -> (
      let rec collect acc line_no = function
        | [] -> None
        | line :: tl when String.trim line = "---" ->
          let body, extra_nl = drop_blank_lines 0 tl in
          Some (List.rev acc, body, line_no + 1 + extra_nl)
        | line :: tl -> collect (line :: acc) (line_no + 1) tl
      in
      match collect [] 2 rest with
      | Some (yaml_lines, body, body_line)
        when yaml_lines <> []
             && List.for_all is_yaml_frontmatter_line yaml_lines ->
        let meta = List.filter_map parse_yaml_entry yaml_lines in
        if meta = [] then fallback else meta, body, body_line
      | _ -> fallback)
    | _ -> fallback

let resolve_status ~i18n ~lang metadata =
  let status_opt =
    List.find_map
      (fun key -> List.assoc_opt key metadata)
      I18n.status_frontmatter_keys
  in
  Option.bind status_opt (fun s ->
      I18n.status_badge ~cfg:i18n lang s
      |> Option.map (fun (key, label, kind) -> { Doc_ir.key; label; kind }))

let is_glossary_file ~glossary_file src_file =
  let base = String.lowercase_ascii (File.basename src_file) in
  List.mem base I18n.glossary_filenames
  ||
  match glossary_file with
  | Some gf -> String.lowercase_ascii (File.basename gf) = base
  | None -> false

let resolve_usages ~index raw_usages =
  List.map
    (fun (mod_name, alias) ->
      let clean = String.trim mod_name in
      {
        Doc_ir.module_name = clean;
        target_slug = Index.resolve_target_opt index clean;
        alias = Option.map String.trim alias;
      })
    raw_usages

let build_glossary ~index local_defs =
  let global_map, _ = Index.global_glossary index in
  if local_defs = [] then Index.global_glossary index
  else
    let map = String.Map.add_seq (List.to_seq local_defs) global_map in
    map, Index.compile_glossary_re map

let is_unicode_word_char (u : Uchar.t) =
  Uucp.Alpha.is_alphabetic u
  || Uucp.Num.numeric_type u <> `None
  || Uchar.to_int u = Char.code '_'

let utf8_uchar_at s pos =
  if pos < 0 || pos >= String.length s then None
  else
    let d = String.get_utf_8_uchar s pos in
    if Uchar.utf_decode_is_valid d then Some (Uchar.utf_decode_uchar d)
    else None

let utf8_uchar_before s pos =
  if pos <= 0 then None
  else
    let rec find_start k =
      if k < 0 then None
      else if Char.code s.[k] land 0xC0 <> 0x80 then utf8_uchar_at s k
      else find_start (k - 1)
    in
    find_start (pos - 1)

let has_word_boundaries s m_start m_end =
  let left_ok =
    match utf8_uchar_before s m_start, utf8_uchar_at s m_start with
    | Some prev, Some first ->
      not (is_unicode_word_char prev && is_unicode_word_char first)
    | _ -> true
  in
  let right_ok =
    match utf8_uchar_before s m_end, utf8_uchar_at s m_end with
    | Some last, Some next ->
      not (is_unicode_word_char last && is_unicode_word_char next)
    | _ -> true
  in
  left_ok && right_ok

let parse_abbrs_in_chunk ~glossary_tbl ~re chunk =
  let len = String.length chunk in
  let emit_text acc start stop =
    if stop > start then
      Doc_ir.Text (String.sub chunk start (stop - start)) :: acc
    else acc
  in
  let next_utf8 pos =
    pos + max 1 (Uchar.utf_decode_length (String.get_utf_8_uchar chunk pos))
  in
  let rec loop plain_start scan_pos acc =
    if scan_pos >= len then emit_text acc plain_start len
    else
      match Re.exec_opt ~pos:scan_pos re chunk with
      | None -> emit_text acc plain_start len
      | Some g -> (
        let m_start, m_end = Re.Group.offset g 0 in
        if m_end <= m_start then loop plain_start (scan_pos + 1) acc
        else
          let term = String.sub chunk m_start (m_end - m_start) in
          match
            if has_word_boundaries chunk m_start m_end then
              String.Map.find_opt term glossary_tbl
            else None
          with
          | Some definition ->
            let acc =
              Doc_ir.Abbr { term; definition; is_code = false }
              :: emit_text acc plain_start m_start
            in
            loop m_end m_end acc
          | None -> loop plain_start (next_utf8 m_start) acc)
  in
  List.rev (loop 0 0 [])

let parse_abbrs_in_text ~glossary_tbl ~terms_re text =
  match terms_re with
  | None -> if text = "" then [] else [Doc_ir.Text text]
  | Some re ->
    Re.split_full html_tag_re text
    |> List.concat_map (function
      | `Delim g -> [Doc_ir.Text (Re.Group.get g 0)]
      | `Text chunk -> parse_abbrs_in_chunk ~glossary_tbl ~re chunk)

type doc_ctx = {
  i18n : I18n.t;
  src_file : string;
  current_dir : string;
  lang : I18n.lang;
  normalized_icons : string String.Map.t;
  index : Index.t;
  on_broken_link : Index.broken_link -> unit;
  glossary_tbl : string String.Map.t;
  terms_re : Re.re option;
  is_glossary : bool;
}

let parse_tooltips_and_abbrs (ctx : doc_ctx) ~start_line text =
  let parse_abbrs s =
    parse_abbrs_in_text ~glossary_tbl:ctx.glossary_tbl ~terms_re:ctx.terms_re s
  in
  if String.Map.is_empty ctx.normalized_icons then parse_abbrs text
  else
    let _, parts =
      List.fold_left_map
        (fun cur_line -> function
          | `Text plain -> cur_line + count_newlines_in plain, parse_abbrs plain
          | `Delim g -> (
            let raw = Re.Group.get g 0 in
            let next_line = cur_line + count_newlines_in raw in
            let cat_key = Re.Group.get g 1 |> String.trim |> I18n.casefold in
            match String.Map.find_opt cat_key ctx.normalized_icons with
            | None -> next_line, parse_abbrs raw
            | Some icon_filename ->
              let target_slug =
                Index.resolve_target ~on_broken_link:ctx.on_broken_link
                  ~src_file:ctx.src_file ~current_dir:ctx.current_dir
                  ~line:cur_line ctx.index icon_filename
              in
              let title =
                if Re.Group.test g 2 then
                  let t = Re.Group.get g 2 |> String.trim in
                  if t = "" then None else Some t
                else None
              in
              ( next_line,
                [
                  Doc_ir.Image
                    { target_slug; alt = cat_key; title; is_icon = true };
                ] )))
        start_line
        (Re.split_full inline_tooltip_re text)
    in
    List.concat parts

let convert_label_tokens (ctx : doc_ctx) tokens =
  let resolve_img ~line target =
    Index.resolve_target ~on_broken_link:ctx.on_broken_link
      ~src_file:ctx.src_file ~current_dir:ctx.current_dir ~line ctx.index target
  in
  List.concat_map
    (function
      | Md_scanner.Plain "" -> []
      | Md_scanner.Plain s -> [Doc_ir.Text s]
      | Md_scanner.Code_fence s -> [Doc_ir.Code_fence s]
      | Md_scanner.Code_span s -> [Doc_ir.Code_span s]
      | Md_scanner.Md_link { is_embed = true; label; url; title; line; _ } ->
        let target_slug = resolve_img ~line url in
        let alt = Md_scanner.plain_text_of_inlines label in
        [Doc_ir.Image { target_slug; alt; title; is_icon = false }]
      | Md_scanner.Md_link { raw; _ } -> [Doc_ir.Text raw]
      | Md_scanner.Wikilink { is_embed = true; target; alias; line; _ } ->
        let target_slug = resolve_img ~line target in
        let alt = Option.value alias ~default:(File.basename target) in
        [Doc_ir.Image { target_slug; alt; title = None; is_icon = false }]
      | Md_scanner.Wikilink { target; alias; _ } ->
        [Doc_ir.Text (Option.value alias ~default:target)])
    tokens

let append_anchor base = function
  | Some a when String.trim a <> "" -> base ^ "#" ^ String.trim a
  | _ -> base

let link_target_of_resolved ~anchor = function
  | Index.Page slug -> Doc_ir.Internal_page { slug; anchor }
  | Index.Asset slug -> Doc_ir.Internal_asset { slug; fragment = anchor }
  | Index.Anchor a -> Doc_ir.Same_page_anchor a
  | Index.External url -> Doc_ir.External_url (append_anchor url anchor)
  | Index.Unresolved raw -> Doc_ir.Unresolved (append_anchor raw anchor)

let convert_wikilink (ctx : doc_ctx) ~is_embed ~target ~anchor ~alias ~line =
  if (not is_embed) && String.uppercase_ascii (String.trim target) = "_TOC_"
  then [Doc_ir.Toc]
  else if target = "" then
    match anchor with
    | None -> []
    | Some a ->
      let label = [Doc_ir.Text (Option.value alias ~default:a)] in
      [
        Doc_ir.Link
          { target = Doc_ir.Same_page_anchor a; label; is_embed = false };
      ]
  else
    let label = match alias with Some al -> [Doc_ir.Text al] | None -> [] in
    let resolved =
      Index.resolve_link ~on_broken_link:ctx.on_broken_link
        ~src_file:ctx.src_file ~current_dir:ctx.current_dir ~line ctx.index
        target
    in
    [
      Doc_ir.Link
        { target = link_target_of_resolved ~anchor resolved; label; is_embed };
    ]

let convert_md_link (ctx : doc_ctx) ~is_embed ~label ~url ~anchor ~title ~line =
  if (not is_embed) && String.uppercase_ascii url = "_TOC_" then [Doc_ir.Toc]
  else if is_embed then
    let target_slug =
      if Index.is_external_url url then url
      else
        Index.resolve_target ~on_broken_link:ctx.on_broken_link
          ~src_file:ctx.src_file ~current_dir:ctx.current_dir ~line ctx.index
          url
    in
    let alt = Md_scanner.plain_text_of_inlines label in
    [Doc_ir.Image { target_slug; alt; title; is_icon = false }]
  else
    let target =
      if Index.is_external_url url then
        Doc_ir.External_url (append_anchor url anchor)
      else
        Index.resolve_link ~on_broken_link:ctx.on_broken_link
          ~src_file:ctx.src_file ~current_dir:ctx.current_dir ~line ctx.index
          url
        |> link_target_of_resolved ~anchor
    in
    [
      Doc_ir.Link
        { target; label = convert_label_tokens ctx label; is_embed = false };
    ]

let parse_inlines (ctx : doc_ctx) ~start_line text =
  let _, parts =
    List.fold_left_map
      (fun cur_line -> function
        | Md_scanner.Plain plain ->
          ( cur_line + count_newlines_in plain,
            parse_tooltips_and_abbrs ctx ~start_line:cur_line plain )
        | Md_scanner.Code_fence seg ->
          cur_line + count_newlines_in seg, [Doc_ir.Code_fence seg]
        | Md_scanner.Code_span inner -> (
          let next_line = cur_line + count_newlines_in inner in
          let trimmed = String.trim inner in
          match String.Map.find_opt trimmed ctx.glossary_tbl with
          | Some definition ->
            ( next_line,
              [Doc_ir.Abbr { term = trimmed; definition; is_code = true }] )
          | None -> next_line, [Doc_ir.Code_span inner])
        | Md_scanner.Wikilink { is_embed; target; anchor; alias; line } ->
          line, convert_wikilink ctx ~is_embed ~target ~anchor ~alias ~line
        | Md_scanner.Md_link { is_embed; raw; label; url; anchor; title; line }
          ->
          ( line + count_newlines_in raw,
            convert_md_link ctx ~is_embed ~label ~url ~anchor ~title ~line ))
      start_line
      (Md_scanner.scan_inlines ~start_line text)
  in
  List.concat parts

let strip_cr = Index.strip_cr

let is_closing_fence ~fch ~flen line =
  match Md_scanner.fence_marker line with
  | Some { ch; len; info = "" } -> ch = fch && len >= flen
  | _ -> false

let split_fenced_blocks ~start_line ~try_block text =
  let lines = Array.of_list (String.split_on_char '\n' text) in
  let total = Array.length lines in
  let flush_prose chunks prose_rev prose_start =
    match prose_rev with
    | [] -> chunks
    | _ ->
      `Prose (prose_start, String.concat "\n" (List.rev prose_rev)) :: chunks
  in
  let push_prose i prose_rev prose_start =
    let prose_start = if prose_rev = [] then start_line + i else prose_start in
    lines.(i) :: prose_rev, prose_start
  in
  let rec loop i in_fence chunks prose_rev prose_start =
    if i >= total then flush_prose chunks prose_rev prose_start
    else
      let line = lines.(i) in
      match in_fence with
      | Some (fch, flen) ->
        let prose_rev, prose_start = push_prose i prose_rev prose_start in
        let next =
          if is_closing_fence ~fch ~flen line then None else in_fence
        in
        loop (i + 1) next chunks prose_rev prose_start
      | None -> (
        match try_block ~lines ~total i with
        | Some (block, next_i) ->
          let chunks = block :: flush_prose chunks prose_rev prose_start in
          loop next_i None chunks [] prose_start
        | None ->
          let prose_rev, prose_start = push_prose i prose_rev prose_start in
          let next =
            match Md_scanner.fence_marker line with
            | Some { ch; len; _ } -> Some (ch, len)
            | None -> None
          in
          loop (i + 1) next chunks prose_rev prose_start)
  in
  List.rev (loop 0 None [] [] start_line)

let split_glossary_blocks ~start_line text =
  let try_block ~lines ~total i =
    match Md_scanner.parse_abbr_def_line lines.(i) with
    | None -> None
    | Some first_entry ->
      let rec collect j acc =
        if j >= total then j, List.rev acc
        else
          match Md_scanner.parse_abbr_def_line lines.(j) with
          | Some e -> collect (j + 1) (e :: acc)
          | None -> j, List.rev acc
      in
      let next_i, entries = collect (i + 1) [first_entry] in
      Some (`Glossary entries, next_i)
  in
  split_fenced_blocks ~start_line ~try_block text

let split_catala_blocks ~start_line text =
  let try_block ~lines ~total i =
    match Md_scanner.fence_marker lines.(i) with
    | Some { ch; len; info } when info = "catala" || info = "catala-metadata" ->
      let is_metadata = info = "catala-metadata" in
      let rec collect j acc =
        if j >= total then j, List.rev acc
        else if is_closing_fence ~fch:ch ~flen:len lines.(j) then
          j + 1, List.rev acc
        else collect (j + 1) (strip_cr lines.(j) :: acc)
      in
      let next_i, code_lines = collect (i + 1) [] in
      Some (`Catala (is_metadata, String.concat "\n" code_lines), next_i)
    | _ -> None
  in
  split_fenced_blocks ~start_line ~try_block text

let rec convert_chunks (ctx : doc_ctx) chunks =
  List.filter_map
    (function
      | Md_scanner.Prose_chunk { text = ""; _ } -> None
      | Md_scanner.Prose_chunk { text = plain; start_line } ->
        Some (Doc_ir.Prose (parse_inlines ctx ~start_line plain))
      | Md_scanner.Heading_chunk { level; title } ->
        Some (Doc_ir.Heading { level; title })
      | Md_scanner.Admonition_chunk
          { kind; adm_type = raw_type; custom_title; body } ->
        let adm_type = String.lowercase_ascii raw_type in
        let title =
          match custom_title with
          | Some t -> t
          | None -> I18n.admonition_title ~cfg:ctx.i18n ctx.lang raw_type
        in
        Some
          (Doc_ir.Admonition
             { kind; adm_type; title; body = convert_chunks ctx body }))
    chunks

let parse_prose_chunk (ctx : doc_ctx) ~start_line text =
  let parse_admonitions ~start_line s =
    Md_scanner.scan_admonitions ~start_line s |> convert_chunks ctx
  in
  if not ctx.is_glossary then parse_admonitions ~start_line text
  else
    split_glossary_blocks ~start_line text
    |> List.concat_map (function
      | `Prose (chunk_line, plain) ->
        parse_admonitions ~start_line:chunk_line plain
      | `Glossary entries ->
        let sorted =
          List.sort
            (fun (a, _) (b, _) ->
              String.compare (I18n.casefold a) (I18n.casefold b))
            entries
        in
        [Doc_ir.Glossary_table sorted])

let extract_local_abbrs = Md_scanner.strip_local_abbrs

let metadata_title metadata =
  match List.assoc_opt "title" metadata with
  | Some t when String.trim t <> "" -> Some t
  | _ -> None

let make_doc_ctx
    ~(options : options)
    ~index
    ~on_broken_link
    ~src_dir
    ~src_file
    ~lang
    ~is_glossary
    local_defs =
  let glossary_tbl, terms_re =
    if is_glossary then String.Map.empty, None
    else build_glossary ~index local_defs
  in
  let rel_src_path = Index.rel_posix ~dir:src_dir src_file in
  let current_dir =
    let d = File.dirname rel_src_path in
    if d = "." then "" else d
  in
  {
    i18n = options.i18n;
    src_file = rel_src_path;
    current_dir;
    lang;
    normalized_icons =
      options.tooltip_icons
      |> List.to_seq
      |> Seq.map (fun (k, v) -> I18n.casefold k, v)
      |> String.Map.of_seq;
    index;
    on_broken_link;
    glossary_tbl;
    terms_re;
    is_glossary;
  }

let from_markdown
    ~(options : options)
    ~index
    ~on_broken_link
    ~src_dir
    ~src_file
    ~current_slug
    ~lang
    ~content =
  let metadata, body, body_line = extract_frontmatter content in
  let file_lang =
    match lang with
    | Some l -> l
    | None -> I18n.detect ~default:options.default_lang ~filename:src_file ()
  in
  let is_glossary =
    is_glossary_file ~glossary_file:options.glossary_file src_file
  in
  let local_defs, body1 =
    if is_glossary then [], body else extract_local_abbrs body
  in
  let ctx =
    make_doc_ctx ~options ~index ~on_broken_link ~src_dir ~src_file
      ~lang:file_lang ~is_glossary local_defs
  in
  let blocks =
    split_catala_blocks ~start_line:body_line body1
    |> List.concat_map (function
      | `Prose (chunk_line, chunk) ->
        parse_prose_chunk ctx ~start_line:chunk_line chunk
      | `Catala (is_metadata, code) -> [Doc_ir.Code_block { is_metadata; code }])
  in
  {
    Doc_ir.lang = file_lang;
    current_slug;
    rel_src_path = ctx.src_file;
    module_name = None;
    title = metadata_title metadata;
    status = resolve_status ~i18n:options.i18n ~lang:file_lang metadata;
    usages = [];
    blocks;
    backlinks = [];
    git_info = Index.get_git_info index ~src_dir ~src_file;
  }

let extract_catala_frontmatter = function
  | Catala_bridge.Raw_text first :: rest ->
    let meta, body, body_line = extract_frontmatter first in
    let rest' =
      if String.trim body = "" then rest
      else Catala_bridge.Raw_text body :: rest
    in
    meta, rest', body_line
  | other -> [], other, 1

let strip_catala_local_abbrs ~is_glossary items =
  if is_glossary then [], items
  else
    let defs_rev, cleaned_items =
      List.fold_left_map
        (fun defs_acc -> function
          | Catala_bridge.Raw_text s ->
            let d, cleaned = extract_local_abbrs s in
            List.rev_append d defs_acc, Catala_bridge.Raw_text cleaned
          | other -> defs_acc, other)
        [] items
    in
    List.rev defs_rev, cleaned_items

let convert_catala_items ctx ~start_line items =
  let advance cur_line end_line ~fallback =
    match end_line with Some l -> l + 1 | None -> cur_line + fallback
  in
  let _, parts =
    List.fold_left_map
      (fun cur_line -> function
        | Catala_bridge.Raw_heading { level; title; end_line } ->
          ( advance cur_line end_line ~fallback:1,
            [Doc_ir.Heading { level; title }] )
        | Catala_bridge.Raw_text text ->
          ( cur_line + count_newlines_in text,
            parse_prose_chunk ctx ~start_line:cur_line text )
        | Catala_bridge.Raw_code_block { is_metadata; code; end_line } ->
          ( advance cur_line end_line ~fallback:(count_newlines_in code + 2),
            [Doc_ir.Code_block { is_metadata; code }] )
        | Catala_bridge.Raw_include { kind; end_line } ->
          advance cur_line end_line ~fallback:1, [Doc_ir.Include kind])
      start_line items
  in
  List.concat parts

let from_catala
    ~(options : options)
    ~index
    ~on_broken_link
    ~src_dir
    ~src_file
    ~current_slug
    (extracted : Catala_bridge.extracted) =
  let file_lang = extracted.lang in
  let metadata, items, start_line =
    extract_catala_frontmatter extracted.items
  in
  let title =
    match metadata_title metadata with
    | Some _ as t -> t
    | None ->
      Option.map
        (fun name ->
          if extracted.module_is_external then
            Printf.sprintf "%s (%s)" name
              (I18n.external_label ~cfg:options.i18n file_lang)
          else name)
        extracted.module_name
  in
  let is_glossary =
    is_glossary_file ~glossary_file:options.glossary_file src_file
  in
  let local_defs, cleaned_items = strip_catala_local_abbrs ~is_glossary items in
  let ctx =
    make_doc_ctx ~options ~index ~on_broken_link ~src_dir ~src_file
      ~lang:file_lang ~is_glossary local_defs
  in
  {
    Doc_ir.lang = file_lang;
    current_slug;
    rel_src_path = ctx.src_file;
    module_name = extracted.module_name;
    title;
    status = resolve_status ~i18n:options.i18n ~lang:file_lang metadata;
    usages = resolve_usages ~index extracted.usages;
    blocks = convert_catala_items ctx ~start_line cleaned_items;
    backlinks = [];
    git_info = Index.get_git_info index ~src_dir ~src_file;
  }
