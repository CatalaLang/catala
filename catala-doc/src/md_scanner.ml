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

type inline_token =
  | Plain of string
  | Code_fence of string
  | Code_span of string
  | Wikilink of {
      is_embed : bool;
      target : string;
      anchor : string option;
      alias : string option;
      line : int;
    }
  | Md_link of {
      is_embed : bool;
      raw : string;
      label : inline_token list;
      url : string;
      anchor : string option;
      title : string option;
      line : int;
    }

type block_chunk =
  | Prose_chunk of { text : string; start_line : int }
  | Heading_chunk of { level : int; title : string }
  | Admonition_chunk of {
      kind : [ `Note | `Collapsible | `Open_collapsible ];
      adm_type : string;
      custom_title : string option;
      body : block_chunk list;
    }

type fence = { ch : char; len : int; info : string }

let is_ws = function ' ' | '\t' -> true | _ -> false

let count_run s ~from ch =
  let slen = String.length s in
  let rec loop i = if i < slen && s.[i] = ch then loop (i + 1) else i - from in
  loop from

let skip_ws s ~from =
  let slen = String.length s in
  let rec loop i = if i < slen && is_ws s.[i] then loop (i + 1) else i in
  loop from

let line_end s ~from =
  Option.value (String.index_from_opt s from '\n') ~default:(String.length s)

let count_newlines s ~from ~stop =
  let rec loop i n =
    if i >= stop then n else loop (i + 1) (if s.[i] = '\n' then n + 1 else n)
  in
  loop from 0

let is_at_line_start s ~at =
  let rec loop i =
    if i = 0 then true
    else
      match s.[i - 1] with
      | '\n' -> true
      | ' ' | '\t' -> loop (i - 1)
      | _ -> false
  in
  loop at

let fence_marker line =
  let s = Index.strip_cr line in
  let slen = String.length s in
  let i = skip_ws s ~from:0 in
  if i < slen && (s.[i] = '`' || s.[i] = '~') then
    let ch = s.[i] in
    let len = count_run s ~from:i ch in
    if len >= 3 then
      let after = i + len in
      let info = String.sub s after (slen - after) |> String.trim in
      if ch = '`' && String.contains info '`' then None
      else Some { ch; len; info }
    else None
  else None

let try_scan_code_fence s ~from =
  if not (is_at_line_start s ~at:from) then None
  else
    let eol = line_end s ~from in
    if eol >= String.length s then None
    else
      match fence_marker (String.sub s from (eol - from)) with
      | None -> None
      | Some { ch = fch; len = flen; _ } ->
        let slen = String.length s in
        let rec scan_lines pos =
          if pos >= slen then slen
          else
            let next_eol = line_end s ~from:pos in
            match fence_marker (String.sub s pos (next_eol - pos)) with
            | Some { ch; len; info = "" } when ch = fch && len >= flen ->
              next_eol
            | _ -> scan_lines (next_eol + 1)
        in
        Some (scan_lines (eol + 1))

let try_scan_code_span s ~from =
  let tick_len = count_run s ~from '`' in
  if tick_len = 0 then None
  else
    let slen = String.length s in
    let start = from + tick_len in
    let rec find i =
      if i >= slen then None
      else if s.[i] = '\n' && i + 1 < slen && s.[i + 1] = '\n' then None
      else if s.[i] = '`' then
        let run = count_run s ~from:i '`' in
        if run = tick_len then Some (i, i + run) else find (i + run)
      else find (i + 1)
    in
    match find start with
    | None -> None
    | Some (close_start, after) ->
      let raw = String.sub s start (close_start - start) in
      let inner =
        let n = String.length raw in
        if
          tick_len > 1
          && n >= 2
          && raw.[0] = ' '
          && raw.[n - 1] = ' '
          && String.exists (fun c -> c <> ' ') raw
        then String.sub raw 1 (n - 2)
        else raw
      in
      Some (Code_span inner, after)

let split_once_trimmed s ch =
  match String.index_opt s ch with
  | None -> s, None
  | Some idx ->
    let left = String.sub s 0 idx in
    let right =
      String.sub s (idx + 1) (String.length s - idx - 1) |> String.trim
    in
    left, if right = "" then None else Some right

let try_scan_wikilink s ~from ~is_embed ~line =
  let slen = String.length s in
  let open_start = if is_embed then from + 1 else from in
  if
    open_start + 1 >= slen || s.[open_start] <> '[' || s.[open_start + 1] <> '['
  then None
  else
    let content_start = open_start + 2 in
    let rec find_close i =
      if i + 1 >= slen || s.[i] = '\n' || s.[i] = '[' then None
      else if s.[i] = ']' && s.[i + 1] = ']' then Some i
      else find_close (i + 1)
    in
    match find_close content_start with
    | None -> None
    | Some close_pos ->
      let inner = String.sub s content_start (close_pos - content_start) in
      let raw_target_part, alias = split_once_trimmed inner '|' in
      let target_part =
        let llen = String.length raw_target_part in
        if
          Option.is_some alias && llen > 0 && raw_target_part.[llen - 1] = '\\'
          (* Handles [[foo\|bar]] in tables *)
        then String.sub raw_target_part 0 (llen - 1)
        else raw_target_part
      in
      let target, anchor = split_once_trimmed target_part '#' in
      let target = String.trim target in
      if target = "" && Option.is_none anchor then None
      else
        Some (Wikilink { is_embed; target; anchor; alias; line }, close_pos + 2)

let find_matching_bracket s ~open_bracket =
  let slen = String.length s in
  let rec loop i depth =
    if i >= slen then None
    else
      match s.[i] with
      | '\\' when i + 1 < slen -> loop (i + 2) depth
      | '\n' when i + 1 < slen && s.[i + 1] = '\n' -> None
      | '`' -> (
        match try_scan_code_span s ~from:i with
        | Some (_, after) -> loop after depth
        | None -> loop (i + 1) depth)
      | '[' -> loop (i + 1) (depth + 1)
      | ']' -> if depth = 0 then Some i else loop (i + 1) (depth - 1)
      | _ -> loop (i + 1) depth
  in
  loop (open_bracket + 1) 0

let scan_angle_url s ~from =
  let slen = String.length s in
  let rec loop i =
    if i >= slen || s.[i] = '\n' then None
    else if s.[i] = '\\' && i + 1 < slen then loop (i + 2)
    else if s.[i] = '>' then Some (String.sub s (from + 1) (i - from - 1), i + 1)
    else loop (i + 1)
  in
  loop (from + 1)

let scan_bare_url s ~from =
  let slen = String.length s in
  let rec loop i depth =
    if i >= slen then None
    else
      match s.[i] with
      | '\\' when i + 1 < slen -> loop (i + 2) depth
      | '(' -> loop (i + 1) (depth + 1)
      | ')' ->
        if depth = 0 then Some (String.sub s from (i - from), i)
        else loop (i + 1) (depth - 1)
      | ' ' | '\t' | '\n' | '\r' ->
        if depth = 0 then Some (String.sub s from (i - from), i) else None
      | _ -> loop (i + 1) depth
  in
  loop from 0

let scan_quoted_title s ~from =
  let slen = String.length s in
  let quote = s.[from] in
  let buf = Buffer.create 32 in
  let rec loop i =
    if i >= slen || s.[i] = '\n' then None
    else if
      s.[i] = '\\' && i + 1 < slen && (s.[i + 1] = quote || s.[i + 1] = '\\')
    then (
      Buffer.add_char buf s.[i + 1];
      loop (i + 2))
    else if s.[i] = quote then
      let after_q = skip_ws s ~from:(i + 1) in
      if after_q < slen && s.[after_q] = ')' then
        let t = String.trim (Buffer.contents buf) in
        Some ((if t = "" then None else Some t), after_q + 1)
      else None
    else (
      Buffer.add_char buf s.[i];
      loop (i + 1))
  in
  loop (from + 1)

let parse_link_destination s ~open_paren =
  let slen = String.length s in
  if open_paren >= slen || s.[open_paren] <> '(' then None
  else
    let u_start = skip_ws s ~from:(open_paren + 1) in
    if u_start >= slen then None
    else
      let url_opt =
        if s.[u_start] = '<' then scan_angle_url s ~from:u_start
        else scan_bare_url s ~from:u_start
      in
      match url_opt with
      | None -> None
      | Some (raw_url, after_url) ->
        let raw_url = String.trim raw_url in
        let p = skip_ws s ~from:after_url in
        if raw_url = "" || p >= slen then None
        else if s.[p] = ')' then Some (raw_url, None, p + 1)
        else if s.[p] = '"' || s.[p] = '\'' then
          Option.map
            (fun (title, after) -> raw_url, title, after)
            (scan_quoted_title s ~from:p)
        else None

let split_url_anchor raw_url =
  match String.index_opt raw_url '#' with
  | None | Some 0 -> raw_url, None
  | Some _ -> split_once_trimmed raw_url '#'

let is_escapable_syntax_char = function
  | '[' | '!' | '`' | '~' | '\\' -> true
  | _ -> false

let rec try_scan_md_link ~is_embed ~from ~line s =
  let slen = String.length s in
  let open_bracket = if is_embed then from + 1 else from in
  match find_matching_bracket s ~open_bracket with
  | Some close_br when close_br + 1 < slen && s.[close_br + 1] = '(' -> (
    match parse_link_destination s ~open_paren:(close_br + 1) with
    | None -> None
    | Some (raw_url, title, after) ->
      let url, anchor = split_url_anchor raw_url in
      let raw_label =
        String.sub s (open_bracket + 1) (close_br - open_bracket - 1)
      in
      let label =
        if raw_label = "" then []
        else if is_embed then [Plain raw_label]
        else scan_inlines ~start_line:line ~allow_links:false raw_label
      in
      let tok =
        Md_link
          {
            is_embed;
            raw = String.sub s from (after - from);
            label;
            url;
            anchor;
            title;
            line;
          }
      in
      Some (tok, after))
  | _ -> None

and try_scan_link ~is_embed ~from ~line s =
  match try_scan_wikilink s ~from ~is_embed ~line with
  | Some _ as hit -> hit
  | None -> try_scan_md_link ~is_embed ~from ~line s

and try_scan_token ~allow_links ~from ~line s =
  let slen = String.length s in
  match s.[from] with
  | ('`' | '~') as ch -> (
    match try_scan_code_fence s ~from with
    | Some after -> Some (Code_fence (String.sub s from (after - from)), after)
    | None when ch = '`' -> try_scan_code_span s ~from
    | None -> None)
  | '!' when from + 1 < slen && s.[from + 1] = '[' ->
    try_scan_link ~is_embed:true ~from ~line s
  | '[' when allow_links -> try_scan_link ~is_embed:false ~from ~line s
  | _ -> None

and scan_inlines ?(start_line = 1) ?(allow_links = true) s =
  let slen = String.length s in
  let plain_buf = Buffer.create 64 in
  let flush_plain tokens =
    if Buffer.length plain_buf > 0 then (
      let tok = Plain (Buffer.contents plain_buf) in
      Buffer.clear plain_buf;
      tok :: tokens)
    else tokens
  in
  let rec loop i line tokens =
    if i >= slen then flush_plain tokens
    else if s.[i] = '\\' && i + 1 < slen && is_escapable_syntax_char s.[i + 1]
    then (
      Buffer.add_substring plain_buf s i 2;
      loop (i + 2) line tokens)
    else
      match try_scan_token ~allow_links ~from:i ~line s with
      | Some (tok, after) ->
        let tokens = tok :: flush_plain tokens in
        loop after (line + count_newlines s ~from:i ~stop:after) tokens
      | None when s.[i] = '`' ->
        let run = count_run s ~from:i '`' in
        Buffer.add_substring plain_buf s i run;
        loop (i + run) line tokens
      | None ->
        let c = s.[i] in
        Buffer.add_char plain_buf c;
        loop (i + 1) (if c = '\n' then line + 1 else line) tokens
  in
  List.rev (loop 0 start_line [])

let plain_text_of_inlines tokens =
  tokens
  |> List.map (function
    | Plain s | Code_fence s -> s
    | Code_span s -> Printf.sprintf "`%s`" s
    | Wikilink { alias = Some a; _ } -> a
    | Wikilink { target; _ } -> target
    | Md_link { raw; _ } -> raw)
  |> String.concat ""

let count_leading_spaces s = count_run s ~from:0 ' '

let is_indented_body_line line =
  let s = Index.strip_cr line in
  String.starts_with ~prefix:"\t" s || count_leading_spaces s >= 2

let parse_admonition_header raw_line =
  let line = Index.strip_cr raw_line in
  let len = String.length line in
  let kind_opt =
    if String.starts_with ~prefix:"???+" line then Some (`Open_collapsible, 4)
    else if String.starts_with ~prefix:"???" line then Some (`Collapsible, 3)
    else if String.starts_with ~prefix:"!!!" line then Some (`Note, 3)
    else None
  in
  match kind_opt with
  | None -> None
  | Some (kind, pos) ->
    if pos >= len || not (is_ws line.[pos]) then None
    else
      let parse_title p =
        match String.index_from_opt line (p + 1) '"' with
        | Some close_q when skip_ws line ~from:(close_q + 1) >= len ->
          Some (String.sub line (p + 1) (close_q - p - 1) |> String.trim)
        | _ -> None
      in
      let type_start = skip_ws line ~from:pos in
      if type_start >= len then None
      else if line.[type_start] = '"' then
        match parse_title type_start with
        | Some t when t <> "" -> Some (kind, "note", Some t)
        | _ -> None
      else
        let rec scan_type i =
          if i < len && (not (is_ws line.[i])) && line.[i] <> '"' then
            scan_type (i + 1)
          else i
        in
        let type_end = scan_type type_start in
        let adm_type = String.sub line type_start (type_end - type_start) in
        let p = skip_ws line ~from:type_end in
        if p >= len then Some (kind, adm_type, None)
        else if line.[p] = '"' then
          Option.map
            (fun t -> kind, adm_type, if t = "" then None else Some t)
            (parse_title p)
        else None

let dedent_lines lines =
  let lines = List.map Index.strip_cr lines in
  let indent_len =
    List.find_map
      (fun line ->
        if String.trim line = "" then None
        else
          let n = count_leading_spaces line in
          if n >= 2 then Some (min 4 n) else None)
      lines
    |> Option.value ~default:4
  in
  let strip_line line =
    let len = String.length line in
    if len = 0 then ""
    else if line.[0] = '\t' then String.sub line 1 (len - 1)
    else
      let n = min indent_len (count_leading_spaces line) in
      String.sub line n (len - n)
  in
  lines |> List.map strip_line |> String.concat "\n" |> String.trim

let parse_atx_heading raw_line =
  let line = Index.strip_cr raw_line in
  let len = String.length line in
  let indent = count_leading_spaces line in
  if indent > 3 || indent >= len || line.[indent] <> '#' then None
  else
    let level = count_run line ~from:indent '#' in
    let after = indent + level in
    if level < 1 || level > 6 || (after < len && not (is_ws line.[after])) then
      None
    else
      let raw_title =
        if after >= len then ""
        else String.sub line after (len - after) |> String.trim
      in
      let title =
        let tlen = String.length raw_title in
        let rec trim_hashes i =
          if i > 0 && raw_title.[i - 1] = '#' then trim_hashes (i - 1) else i
        in
        let k = trim_hashes tlen in
        if k < tlen && (k = 0 || is_ws raw_title.[k - 1]) then
          String.sub raw_title 0 k |> String.trim
        else raw_title
      in
      if title = "" then None else Some (level, title)

let step_fence in_fence line =
  match in_fence, fence_marker line with
  | Some (fch, flen), Some { ch; len; info = "" } when ch = fch && len >= flen
    ->
    true, None
  | Some _, _ -> true, in_fence
  | None, Some { ch; len; _ } -> true, Some (ch, len)
  | None, None -> false, None

let collect_admonition_body lines ~from =
  let total = Array.length lines in
  let rec loop i last_nonblank acc =
    if i >= total then last_nonblank
    else
      let l = lines.(i) in
      if String.trim (Index.strip_cr l) = "" then
        loop (i + 1) last_nonblank (l :: acc)
      else if is_indented_body_line l then
        loop (i + 1) (Some (i, l :: acc)) (l :: acc)
      else last_nonblank
  in
  Option.map
    (fun (last_idx, body_rev) -> last_idx, List.rev body_rev)
    (loop from None [])

let rec scan_admonitions ?(start_line = 1) text =
  let lines = Array.of_list (String.split_on_char '\n' text) in
  let total = Array.length lines in
  let flush_prose chunks prose_lines prose_start =
    match prose_lines with
    | [] -> chunks
    | _ ->
      let s = String.concat "\n" (List.rev prose_lines) in
      if s = "" then chunks
      else Prose_chunk { text = s; start_line = prose_start } :: chunks
  in
  let push_prose line_idx prose_lines prose_start =
    let prose_start =
      if prose_lines = [] then start_line + line_idx else prose_start
    in
    lines.(line_idx) :: prose_lines, prose_start
  in
  let rec loop i in_fence chunks prose_lines prose_start =
    if i >= total then flush_prose chunks prose_lines prose_start
    else
      let line = lines.(i) in
      match step_fence in_fence line with
      | true, next_fence ->
        let prose_lines, prose_start = push_prose i prose_lines prose_start in
        loop (i + 1) next_fence chunks prose_lines prose_start
      | false, _ -> (
        match parse_admonition_header line with
        | Some (kind, adm_type, custom_title) -> (
          match collect_admonition_body lines ~from:(i + 1) with
          | None ->
            let prose_lines, prose_start =
              push_prose i prose_lines prose_start
            in
            loop (i + 1) None chunks prose_lines prose_start
          | Some (last_idx, body_lines) ->
            let chunks = flush_prose chunks prose_lines prose_start in
            let body =
              scan_admonitions
                ~start_line:(start_line + i + 1)
                (dedent_lines body_lines)
            in
            let chunks =
              Admonition_chunk { kind; adm_type; custom_title; body } :: chunks
            in
            loop (last_idx + 1) None chunks [] prose_start)
        | None -> (
          match parse_atx_heading line with
          | Some (level, title) ->
            let chunks =
              Heading_chunk { level; title }
              :: flush_prose chunks prose_lines prose_start
            in
            loop (i + 1) None chunks [] prose_start
          | None ->
            let prose_lines, prose_start =
              push_prose i prose_lines prose_start
            in
            loop (i + 1) None chunks prose_lines prose_start))
  in
  List.rev (loop 0 None [] [] start_line)

let split_pipe_cells line =
  let s = String.trim line in
  let len = String.length s in
  if len = 0 || s.[0] <> '|' then None
  else
    let stop =
      if len > 1 && s.[len - 1] = '|' && not (len > 2 && s.[len - 2] = '\\')
      then len - 1
      else len
    in
    let rec loop i cell_start in_code in_wiki acc =
      if i >= stop then
        Some (List.rev (String.sub s cell_start (stop - cell_start) :: acc))
      else
        match s.[i] with
        | '\\' when (not in_code) && i + 1 < stop ->
          loop (i + 2) cell_start in_code in_wiki acc
        | '`' -> loop (i + 1) cell_start (not in_code) in_wiki acc
        | '[' when (not in_code) && i + 1 < stop && s.[i + 1] = '[' ->
          loop (i + 2) cell_start in_code true acc
        | ']' when (not in_code) && in_wiki && i + 1 < stop && s.[i + 1] = ']'
          ->
          loop (i + 2) cell_start in_code false acc
        | '|' when (not in_code) && not in_wiki ->
          let cell = String.sub s cell_start (i - cell_start) in
          loop (i + 1) (i + 1) false false (cell :: acc)
        | _ -> loop (i + 1) cell_start in_code in_wiki acc
    in
    loop 1 1 false false []

let is_separator_cell cell =
  let s = String.trim cell in
  let len = String.length s in
  if len = 0 then false
  else
    let lo = if s.[0] = ':' then 1 else 0 in
    let hi = if s.[len - 1] = ':' then len - 1 else len in
    hi > lo && String.for_all (( = ) '-') (String.sub s lo (hi - lo))

let parse_abbr_def_line line =
  let s = Index.strip_cr line in
  let len = String.length s in
  if len >= 5 && s.[0] = '*' && s.[1] = '[' then
    match String.index_from_opt s 2 ']' with
    | Some close_br when close_br + 1 < len && s.[close_br + 1] = ':' ->
      let term = String.sub s 2 (close_br - 2) |> String.trim in
      let def =
        String.sub s (close_br + 2) (len - close_br - 2) |> String.trim
      in
      if term <> "" && def <> "" then Some (term, def) else None
    | _ -> None
  else None

let strip_local_abbrs text =
  let lines = String.split_on_char '\n' text in
  let rec loop in_fence defs_rev kept_rev = function
    | [] -> List.rev defs_rev, String.concat "\n" (List.rev kept_rev)
    | line :: rest -> (
      match step_fence in_fence line with
      | true, next_fence -> loop next_fence defs_rev (line :: kept_rev) rest
      | false, _ -> (
        match parse_abbr_def_line line with
        | Some def -> loop None (def :: defs_rev) ("" :: kept_rev) rest
        | None -> loop None defs_rev (line :: kept_rev) rest))
  in
  loop None [] [] lines
