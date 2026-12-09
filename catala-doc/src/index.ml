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

type git_info = { author : string; date : string; hash : string }

type broken_link = {
  src_file : string option;
  line : int option;
  target : string;
}

type indexed_entry = Indexed_page of string | Indexed_asset of string

let entry_slug = function Indexed_page s | Indexed_asset s -> s

type resolved_target =
  | Page of string
  | Asset of string
  | External of string
  | Anchor of string
  | Unresolved of string

type t = {
  file_index : indexed_entry String.Map.t;
  path_index : indexed_entry String.Map.t;
  git_cache : git_info String.Map.t;
  global_glossary : string String.Map.t * Re.re option;
  ambiguous_names : (string * string * string) list;
      (** [(name, shadowed_slug, winning_slug)] in discovery order. *)
  detected_lang : I18n.lang option;
}

let empty =
  {
    file_index = String.Map.empty;
    path_index = String.Map.empty;
    git_cache = String.Map.empty;
    global_glossary = String.Map.empty, None;
    ambiguous_names = [];
    detected_lang = None;
  }

let ambiguous_names t = t.ambiguous_names
let global_glossary t = t.global_glossary
let detected_lang t = t.detected_lang
let ignored_dirs = [".git"; "_targets"; "_build"]

let ignored_files =
  [".gitignore"; "clerk.toml"; "docgen.toml"; ".catala-doc-manifest"]

let ignored_target_exts = ["xls"; "xlsx"; "pdf"; "docx"; "csv"; "zip"]
let image_exts = ["png"; "jpg"; "jpeg"; "svg"; "gif"]

let compile_glossary_re map =
  let terms =
    String.Map.fold (fun k _ acc -> k :: acc) map []
    |> List.sort (fun a b -> compare (String.length b) (String.length a))
  in
  if terms = [] then None else Some Re.(compile (alt (List.map str terms)))

let compound_ext_re =
  let exts =
    List.map fst Cli.extensions @ ["catala"; "md"]
    |> List.sort (fun a b -> compare (String.length b) (String.length a))
  in
  Re.(compile (no_case (seq [char '.'; alt (List.map str exts); eos])))

let abbr_def_re =
  Re.Perl.compile_pat ~opts:[`Multiline] "^\\*\\[([^\\]]+)\\]:\\s*(.+)$"

let normalize_slashes s = String.map (function '\\' -> '/' | c -> c) s
let rel_posix ~dir path = File.make_relative_to ~dir path |> normalize_slashes

let resolve_existing_file ~src_dir path =
  if Sys.file_exists path then Some path
  else if Filename.is_relative path then
    let in_src = File.(src_dir / path) in
    if Sys.file_exists in_src then Some in_src else None
  else None

let strip_cr s =
  let len = String.length s in
  if len > 0 && s.[len - 1] = '\r' then String.sub s 0 (len - 1) else s

let strip_compound_ext path =
  Re.replace_string compound_ext_re ~by:"" path |> String.trim

let strip_leading_slash s =
  if String.starts_with ~prefix:"/" s then String.sub s 1 (String.length s - 1)
  else s

let join_rel dir name = if dir = "" || dir = "." then name else dir ^ "/" ^ name
let extract_base_stem path = File.basename path |> strip_compound_ext

let is_doc_file filename =
  Option.is_some (List.assoc_opt (File.extension filename) Cli.extensions)
  || String.ends_with ~suffix:".md" (String.lowercase_ascii filename)

let external_url_prefixes = ["http://"; "https://"; "mailto:"; "ftp:"; "file:"]

let is_external_url s =
  List.exists (fun prefix -> String.starts_with ~prefix s) external_url_prefixes

let is_anchor s = String.starts_with ~prefix:"#" s

let should_ignore_target target =
  let clean = String.trim target in
  let upper = String.uppercase_ascii clean in
  if upper = "_TOC_" || is_anchor clean || is_external_url clean then true
  else
    let without_anchor =
      match String.split_on_char '#' clean with h :: _ -> h | [] -> clean
    in
    let ext = File.extension without_anchor |> String.lowercase_ascii in
    List.mem ext ignored_target_exts

let make_slug ~rel_dir ~stem =
  let parts =
    List.filter (fun s -> s <> "" && s <> ".") [normalize_slashes rel_dir; stem]
  in
  String.concat "/" parts

let fold_files
    ~src_dir
    ?(extra_ignored_dirs = [])
    ?(extra_ignored_files = [])
    fn
    init =
  let ignored_dir_set =
    String.Set.of_list (ignored_dirs @ extra_ignored_dirs)
  in
  let ignored_file_set =
    String.Set.of_list (ignored_files @ extra_ignored_files)
  in
  let rec loop rel_dir acc0 =
    let full_dir = if rel_dir = "" then src_dir else File.(src_dir / rel_dir) in
    let entries =
      try Sys.readdir full_dir |> Array.to_list |> List.sort String.compare
      with Sys_error _ -> []
    in
    List.fold_left
      (fun acc name ->
        if not (File.not_hidden name) then acc
        else
          let rel_path = if rel_dir = "" then name else File.(rel_dir / name) in
          let full_path = File.(src_dir / rel_path) in
          let is_dir =
            try Sys.is_directory full_path with Sys_error _ -> false
          in
          let norm_rel = normalize_slashes rel_path in
          if is_dir then
            if
              String.Set.mem name ignored_dir_set
              || String.Set.mem norm_rel ignored_dir_set
            then acc
            else loop rel_path acc
          else if
            String.Set.mem name ignored_file_set
            || String.Set.mem norm_rel ignored_file_set
          then acc
          else fn acc ~rel_dir ~filename:name ~full_path)
      acc0 entries
  in
  loop "" init

let walk_files
    ~src_dir
    ?(extra_ignored_dirs = [])
    ?(extra_ignored_files = [])
    fn =
  fold_files ~src_dir ~extra_ignored_dirs ~extra_ignored_files
    (fun () ~rel_dir ~filename ~full_path -> fn ~rel_dir ~filename ~full_path)
    ()

let lookup_by_name ~prefer_raw t path =
  let no_slash = strip_leading_slash path in
  let raw_key = File.basename no_slash |> I18n.casefold in
  let stem_key = extract_base_stem no_slash |> I18n.casefold in
  let first, second =
    if prefer_raw then raw_key, stem_key else stem_key, raw_key
  in
  match String.Map.find_opt first t.file_index with
  | Some _ as res -> res
  | None -> String.Map.find_opt second t.file_index

let find_asset_opt t raw_target =
  let clean = normalize_slashes (String.trim raw_target) in
  Option.map entry_slug (lookup_by_name ~prefer_raw:true t clean)

let normalize_rel_path path =
  let parts = String.split_on_char '/' (normalize_slashes path) in
  let rec collapse acc = function
    | [] -> List.rev acc
    | ("" | ".") :: tl -> collapse acc tl
    | ".." :: tl -> (
      match acc with [] -> collapse acc tl | _ :: rest -> collapse rest tl)
    | seg :: tl -> collapse (seg :: acc) tl
  in
  String.concat "/" (collapse [] parts)

let lookup_in_path_index t candidate =
  let norm = normalize_rel_path candidate in
  if norm = "" then None
  else
    let stem_key = strip_compound_ext norm |> I18n.casefold in
    match String.Map.find_opt stem_key t.path_index with
    | Some _ as res -> res
    | None -> String.Map.find_opt (I18n.casefold norm) t.path_index

let lookup_target ?current_dir t clean =
  let is_dot_rel =
    String.starts_with ~prefix:"./" clean
    || String.starts_with ~prefix:"../" clean
  in
  let path_hit =
    let from_current =
      match current_dir with
      | Some dir when not (String.starts_with ~prefix:"/" clean) ->
        lookup_in_path_index t (join_rel dir clean)
      | _ -> None
    in
    match from_current with
    | Some _ as hit -> hit
    | None ->
      if (not is_dot_rel) && String.contains clean '/' then
        lookup_in_path_index t clean
      else None
  in
  match path_hit with
  | Some _ as res -> res
  | None -> lookup_by_name ~prefer_raw:false t clean

let resolve_link ?on_broken_link ?src_file ?current_dir ?line t raw_target =
  let clean = normalize_slashes (String.trim raw_target) in
  if is_external_url clean then External clean
  else if is_anchor clean then
    Anchor (String.sub clean 1 (String.length clean - 1))
  else
    match lookup_target ?current_dir t clean with
    | Some (Indexed_page slug) -> Page slug
    | Some (Indexed_asset slug) -> Asset slug
    | None ->
      if should_ignore_target clean then Unresolved clean
      else (
        Option.iter
          (fun f -> f { src_file; line; target = String.trim raw_target })
          on_broken_link;
        Unresolved (strip_leading_slash clean |> strip_compound_ext))

let resolve_target ?on_broken_link ?src_file ?current_dir ?line t raw_target =
  match
    resolve_link ?on_broken_link ?src_file ?current_dir ?line t raw_target
  with
  | Page s | Asset s | External s | Unresolved s -> s
  | Anchor a -> "#" ^ a

let resolve_target_opt ?current_dir t raw_target =
  match resolve_link ?current_dir t raw_target with
  | Page s | Asset s -> Some s
  | External _ | Anchor _ | Unresolved _ -> None

let decode_git_quoted_path raw =
  let s = String.trim raw in
  let len = String.length s in
  let unquoted =
    if len >= 2 && s.[0] = '"' && s.[len - 1] = '"' then String.sub s 1 (len - 2)
    else s
  in
  let ulen = String.length unquoted in
  let buf = Buffer.create ulen in
  let rec loop i =
    if i >= ulen then Buffer.contents buf
    else if unquoted.[i] = '\\' && i + 1 < ulen then (
      match unquoted.[i + 1] with
      | '0' .. '3' when i + 3 < ulen -> (
        match int_of_string_opt ("0o" ^ String.sub unquoted (i + 1) 3) with
        | Some code when code <= 255 ->
          Buffer.add_char buf (Char.chr code);
          loop (i + 4)
        | _ ->
          Buffer.add_char buf '\\';
          loop (i + 1))
      | c ->
        let mapped =
          match c with 't' -> '\t' | 'n' -> '\n' | 'r' -> '\r' | _ -> c
        in
        Buffer.add_char buf mapped;
        loop (i + 2))
    else (
      Buffer.add_char buf unquoted.[i];
      loop (i + 1))
  in
  loop 0 |> normalize_slashes

let fold_git_lines ~cwd args f init =
  let argv =
    Array.of_list
      ("git" :: "-c" :: "core.quotePath=false" :: "-C" :: cwd :: args)
  in
  try
    let r_fd, w_fd = Unix.pipe ~cloexec:true () in
    let devnull = Unix.openfile Filename.null [Unix.O_RDWR] 0 in
    let pid_opt =
      try
        let pid = Unix.create_process "git" argv devnull w_fd devnull in
        Some pid
      with Unix.Unix_error _ -> None
    in
    Unix.close devnull;
    Unix.close w_fd;
    match pid_opt with
    | None ->
      Unix.close r_fd;
      init
    | Some pid ->
      let ic = Unix.in_channel_of_descr r_fd in
      Fun.protect
        ~finally:(fun () ->
          close_in_noerr ic;
          let rec wait () =
            try ignore (Unix.waitpid [] pid)
            with Unix.Unix_error (Unix.EINTR, _, _) -> wait ()
          in
          wait ())
        (fun () ->
          let rec read acc =
            match input_line ic with
            | line -> read (f acc line)
            | exception End_of_file -> acc
          in
          read init)
  with Unix.Unix_error _ | Sys_error _ -> init

let git_lines ~cwd args =
  fold_git_lines ~cwd args (fun acc line -> line :: acc) [] |> List.rev

let load_git_history ~src_dir =
  let offset_prefix =
    match git_lines ~cwd:src_dir ["rev-parse"; "--show-prefix"] with
    | p :: _ ->
      let p = normalize_slashes (String.trim p) in
      if p = "" || String.ends_with ~suffix:"/" p then p else p ^ "/"
    | [] -> ""
  in
  let git_cache, _ =
    fold_git_lines ~cwd:src_dir
      [
        "log";
        "--format=COMMIT:%an%x1f%ad%x1f%h";
        "--date=format:%Y-%m-%d";
        "--name-only";
        "--";
        ".";
      ]
      (fun (git_cache, current_meta) raw_line ->
        let line = strip_cr raw_line in
        if String.trim line = "" then git_cache, current_meta
        else if String.starts_with ~prefix:"COMMIT:" line then
          let payload = String.sub line 7 (String.length line - 7) in
          match String.split_on_char '\x1f' payload with
          | [author; date; hash] -> git_cache, Some { author; date; hash }
          | _ -> git_cache, current_meta
        else
          match current_meta with
          | None -> git_cache, current_meta
          | Some meta ->
            let clean_path =
              let len = String.length line in
              if len >= 2 && line.[0] = '"' && line.[len - 1] = '"' then
                decode_git_quoted_path line
              else normalize_slashes line
            in
            let rel_to_src =
              if
                offset_prefix <> ""
                && String.starts_with ~prefix:offset_prefix clean_path
              then
                String.sub clean_path
                  (String.length offset_prefix)
                  (String.length clean_path - String.length offset_prefix)
              else clean_path
            in
            let key = I18n.casefold rel_to_src in
            let git_cache =
              if String.Map.mem key git_cache then git_cache
              else String.Map.add key meta git_cache
            in
            git_cache, current_meta)
      (String.Map.empty, None)
  in
  git_cache

let resolve_glossary_file
    ~src_dir
    ?(extra_ignored_dirs = [])
    ?(extra_ignored_files = [])
    glossary_opt =
  match glossary_opt with
  | Some path -> resolve_existing_file ~src_dir path
  | None -> (
    let at_root =
      List.find_map
        (fun name ->
          let candidate = File.(src_dir / name) in
          if Sys.file_exists candidate then Some candidate else None)
        I18n.glossary_filenames
    in
    match at_root with
    | Some _ as found -> found
    | None ->
      fold_files ~src_dir ~extra_ignored_dirs ~extra_ignored_files
        (fun found ~rel_dir:_ ~filename ~full_path ->
          match found with
          | Some _ -> found
          | None ->
            if
              List.mem (String.lowercase_ascii filename) I18n.glossary_filenames
            then Some full_path
            else None)
        None)

let load_glossary ~src_dir ~extra_ignored_dirs ~extra_ignored_files glossary_opt
    =
  match
    resolve_glossary_file ~src_dir ~extra_ignored_dirs ~extra_ignored_files
      glossary_opt
  with
  | None -> String.Map.empty
  | Some full_path ->
    let content = File.contents full_path in
    Re.all abbr_def_re content
    |> List.fold_left
         (fun acc g ->
           try
             let term = Re.Group.get g 1 |> String.trim in
             let def = Re.Group.get g 2 |> String.trim in
             String.Map.add term def acc
           with Not_found -> acc)
         String.Map.empty

let add_fallbacks index pairs =
  List.fold_left
    (fun acc (key, entry) ->
      if String.Map.mem key acc then acc
      else acc |> String.Map.add key entry |> String.Map.add (key ^ ".md") entry)
    index (List.rev pairs)

type build_acc = {
  b_file_index : indexed_entry String.Map.t;
  b_path_index : indexed_entry String.Map.t;
  b_ambiguous : (string * string * string) list;
  b_fallbacks : (string * indexed_entry) list;
  b_path_fallbacks : (string * indexed_entry) list;
  b_lang_counts : (I18n.lang * int) String.Map.t;
}

let build
    ~src_dir
    ~glossary_file
    ?(extra_ignored_dirs = [])
    ?(extra_ignored_files = [])
    () =
  let glossary_map =
    load_glossary ~src_dir ~extra_ignored_dirs ~extra_ignored_files
      glossary_file
  in
  let global_glossary = glossary_map, compile_glossary_re glossary_map in
  let init =
    {
      b_file_index = String.Map.empty;
      b_path_index = String.Map.empty;
      b_ambiguous = [];
      b_fallbacks = [];
      b_path_fallbacks = [];
      b_lang_counts = String.Map.empty;
    }
  in
  let acc =
    fold_files ~src_dir ~extra_ignored_dirs ~extra_ignored_files
      (fun acc ~rel_dir ~filename ~full_path:_ ->
        let b_lang_counts =
          match List.assoc_opt (File.extension filename) Cli.extensions with
          | Some l ->
            let k = I18n.to_string l in
            String.Map.update k
              (function Some (_, n) -> Some (l, n + 1) | None -> Some (l, 1))
              acc.b_lang_counts
          | None -> acc.b_lang_counts
        in
        let stem = extract_base_stem filename in
        let slug = make_slug ~rel_dir ~stem in
        let is_page = is_doc_file filename in
        let entry = if is_page then Indexed_page slug else Indexed_asset slug in
        let key_base = I18n.casefold stem in
        let b_ambiguous =
          match String.Map.find_opt key_base acc.b_file_index with
          | Some prev when entry_slug prev <> slug ->
            (stem, entry_slug prev, slug) :: acc.b_ambiguous
          | _ -> acc.b_ambiguous
        in
        let b_file_index =
          acc.b_file_index
          |> String.Map.add key_base entry
          |> String.Map.add (I18n.casefold filename) entry
          |> String.Map.add (key_base ^ ".md") entry
        in
        let clean_dir = normalize_slashes rel_dir in
        let rel_stem = join_rel clean_dir stem in
        let rel_file = join_rel clean_dir filename in
        let b_path_index =
          acc.b_path_index
          |> String.Map.add (I18n.casefold rel_stem) entry
          |> String.Map.add (I18n.casefold rel_file) entry
          |> String.Map.add (I18n.casefold (rel_stem ^ ".md")) entry
          |> String.Map.add (I18n.casefold slug) entry
        in
        let b_fallbacks, b_path_fallbacks =
          if is_page && String.contains stem '.' then
            let prefix_stem = File.remove_extension stem in
            if prefix_stem <> "" && prefix_stem <> stem then
              let rel_prefix = join_rel clean_dir prefix_stem in
              ( (I18n.casefold prefix_stem, entry) :: acc.b_fallbacks,
                (I18n.casefold rel_prefix, entry) :: acc.b_path_fallbacks )
            else acc.b_fallbacks, acc.b_path_fallbacks
          else acc.b_fallbacks, acc.b_path_fallbacks
        in
        {
          b_file_index;
          b_path_index;
          b_ambiguous;
          b_fallbacks;
          b_path_fallbacks;
          b_lang_counts;
        })
      init
  in
  let file_index = add_fallbacks acc.b_file_index acc.b_fallbacks in
  let path_index = add_fallbacks acc.b_path_index acc.b_path_fallbacks in
  let detected_lang =
    String.Map.bindings acc.b_lang_counts
    |> List.sort (fun (k1, (_, c1)) (k2, (_, c2)) ->
        match Int.compare c2 c1 with 0 -> String.compare k1 k2 | d -> d)
    |> function (_, (lang, _)) :: _ -> Some lang | [] -> None
  in
  let git_cache = load_git_history ~src_dir in
  {
    file_index;
    path_index;
    git_cache;
    global_glossary;
    ambiguous_names = List.rev acc.b_ambiguous;
    detected_lang;
  }

let get_git_info t ~src_dir ~src_file =
  let rel = rel_posix ~dir:src_dir src_file in
  String.Map.find_opt (I18n.casefold rel) t.git_cache

type serializable = {
  s_file_index : (string * indexed_entry) list;
  s_path_index : (string * indexed_entry) list;
  s_git_cache : (string * git_info) list;
  s_glossary : (string * string) list;
  s_ambiguous_names : (string * string * string) list;
  s_detected_lang : I18n.lang option;
}

let map_of_bindings bindings = String.Map.of_seq (List.to_seq bindings)

let to_serializable (t : t) : serializable =
  {
    s_file_index = String.Map.bindings t.file_index;
    s_path_index = String.Map.bindings t.path_index;
    s_git_cache = String.Map.bindings t.git_cache;
    s_glossary = String.Map.bindings (fst t.global_glossary);
    s_ambiguous_names = t.ambiguous_names;
    s_detected_lang = t.detected_lang;
  }

let of_serializable (s : serializable) : t =
  let glossary_map = map_of_bindings s.s_glossary in
  {
    file_index = map_of_bindings s.s_file_index;
    path_index = map_of_bindings s.s_path_index;
    git_cache = map_of_bindings s.s_git_cache;
    global_glossary = glossary_map, compile_glossary_re glossary_map;
    ambiguous_names = s.s_ambiguous_names;
    detected_lang = s.s_detected_lang;
  }
