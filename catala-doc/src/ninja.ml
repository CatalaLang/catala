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

type index_stamp = {
  idx_runtime : string;
  idx_src_dir : string;
  idx_glossary : string option;
  idx_ignored_dirs : string list;
  idx_ignored_files : string list;
}
[@@warning "-69"]

type parse_stamp = {
  p_runtime : string;
  p_src_dir : string;
  p_lang : I18n.lang option;
  p_strict : bool;
  p_ignore_tests : bool;
  p_glossary : string option;
  p_icons : (string * string) list;
  p_i18n : (string * string) list;
  p_status : (string * string) list;
}
[@@warning "-69"]

type emit_stamp = {
  e_runtime : string;
  e_target : string;
  e_out_dir : string;
  e_lang : I18n.lang option;
  e_css : string option;
  e_repo : Config.repo option;
  e_admonition_icons : (string * string) list;
  e_i18n : (string * string) list;
  e_status : (string * string) list;
  e_status_colors : (string * string) list;
}
[@@warning "-69"]

module Index_stamp_cache = Cache.Make (struct
  type t = index_stamp

  let tag = "index_stamp"
end)

module Parse_stamp_cache = Cache.Make (struct
  type t = parse_stamp

  let tag = "parse_stamp"
end)

module Emit_stamp_cache = Cache.Make (struct
  type t = emit_stamp

  let tag = "emit_stamp"
end)

let resolve_git_deps ~(src_dir : string) =
  match
    Index.git_lines ~cwd:src_dir
      [
        "rev-parse";
        "--git-dir";
        "--git-common-dir";
        "--symbolic-full-name";
        "HEAD";
      ]
  with
  | [git_dir; common_dir; head_ref] ->
    let resolve d =
      if Filename.is_relative d then File.(src_dir / d) |> File.clean_path
      else d
    in
    let git_dir = resolve git_dir in
    let common_dir = resolve common_dir in
    let ref_candidates =
      if head_ref = "" || head_ref = "HEAD" then []
      else if common_dir = git_dir then [File.(git_dir / head_ref)]
      else [File.(git_dir / head_ref); File.(common_dir / head_ref)]
    in
    let candidates =
      (File.(git_dir / "HEAD") :: ref_candidates)
      @ [File.(common_dir / "packed-refs")]
    in
    List.filter Sys.file_exists candidates
  | _ -> []

let ninja_escape s =
  let buf = Buffer.create (String.length s) in
  String.iter
    (function
      | '$' -> Buffer.add_string buf "$$"
      | ' ' -> Buffer.add_string buf "$ "
      | ':' -> Buffer.add_string buf "$:"
      | '\n' -> Buffer.add_string buf "$\n"
      | c -> Buffer.add_char buf c)
    s;
  Buffer.contents buf

let escape_ninja_dollars s =
  let buf = Buffer.create (String.length s) in
  String.iter
    (function
      | '$' -> Buffer.add_string buf "$$"
      | '\n' -> Buffer.add_string buf "$\n"
      | c -> Buffer.add_char buf c)
    s;
  Buffer.contents buf

let ninja_quote_var s = escape_ninja_dollars (Filename.quote s)

let next_pow2 n =
  let rec loop p = if p >= n then p else loop (p * 2) in
  loop 1

type doc_entry = {
  src : File.t;
  key : string;
  dest : File.t;
  ir : File.t;
  meta : File.t;
  pi : File.t;
}

let ninja_paths paths = paths |> List.map ninja_escape |> String.concat " "

let partition_batches ~size (entries : doc_entry list) =
  let size = max 1 size in
  if size = 1 then List.map (fun e -> e.key, [e]) entries
  else
    let n = List.length entries in
    if n = 0 then []
    else
      let num_buckets = next_pow2 (max 1 ((n + size - 1) / size)) in
      let buckets = Array.make num_buckets [] in
      List.iter
        (fun e ->
          let h = int_of_string ("0x" ^ String.sub e.key 0 4) in
          let idx = h mod num_buckets in
          buckets.(idx) <- e :: buckets.(idx))
        entries;
      List.init num_buckets (fun i -> i, buckets.(i))
      |> List.filter_map (function
        | _, [] -> None
        | i, rev_items ->
          let bkey = Printf.sprintf "b%d_%d" num_buckets i in
          Some (bkey, List.rev rev_items))

let scan_sources
    ~(cfg : Config.t)
    ~out_dir
    ~file_ext
    ~extra_ignored_dirs
    ~extra_ignored_files =
  let docs, assets, all_sources, _ =
    Index.fold_files ~src_dir:cfg.src_dir ~extra_ignored_dirs
      ~extra_ignored_files
      (fun (docs, assets, all_sources, dest_owners) ~rel_dir ~filename
           ~full_path ->
        let all_sources = full_path :: all_sources in
        let rel_posix = Index.rel_posix ~dir:cfg.src_dir full_path in
        match Compiler.classify_file full_path with
        | Compiler.Catala | Compiler.Markdown ->
          let label = Index.extract_base_stem filename in
          let dest = Pipeline.out_path ~out_dir ~rel_dir (label ^ file_ext) in
          let dest_owners =
            Pipeline.check_dest_unique dest_owners ~src:full_path ~dest
          in
          (full_path, rel_posix, dest) :: docs, assets, all_sources, dest_owners
        | Compiler.Asset ->
          let dest = Pipeline.out_path ~out_dir ~rel_dir filename in
          let dest_owners =
            Pipeline.check_dest_unique dest_owners ~src:full_path ~dest
          in
          docs, (full_path, dest, rel_posix) :: assets, all_sources, dest_owners)
      ([], [], [], String.Map.empty)
  in
  List.rev docs, List.rev assets, List.rev all_sources

let write_stamps
    ~(cfg : Config.t)
    ~cache_dir
    ~glossary_file
    ~extra_ignored_dirs
    ~extra_ignored_files =
  let rstamp = Cache.runtime_stamp () in
  let index_stamp = File.(cache_dir / "index.stamp") in
  Index_stamp_cache.write_if_changed index_stamp
    {
      idx_runtime = rstamp;
      idx_src_dir = cfg.src_dir;
      idx_glossary = glossary_file;
      idx_ignored_dirs = extra_ignored_dirs;
      idx_ignored_files = extra_ignored_files;
    };
  let parse_stamp = File.(cache_dir / "parse.stamp") in
  Parse_stamp_cache.write_if_changed parse_stamp
    {
      p_runtime = rstamp;
      p_src_dir = cfg.src_dir;
      p_lang = cfg.lang;
      p_strict = cfg.strict;
      p_ignore_tests = cfg.ignore_tests;
      p_glossary = glossary_file;
      p_icons = cfg.icons;
      p_i18n = cfg.i18n_overrides;
      p_status = cfg.status_aliases;
    };
  let emit_stamp = File.(cache_dir / "emit.stamp") in
  Emit_stamp_cache.write_if_changed emit_stamp
    {
      e_runtime = rstamp;
      e_target = cfg.target;
      e_out_dir = cfg.out_dir;
      e_lang = cfg.lang;
      e_css = cfg.css;
      e_repo = cfg.repo;
      e_admonition_icons = cfg.admonition_icons;
      e_i18n = cfg.i18n_overrides;
      e_status = cfg.status_aliases;
      e_status_colors = cfg.status_colors;
    };
  index_stamp, parse_stamp, emit_stamp

let pp_ninja_rules ppf ~cache_dir ~catala_doc_exe ~config_args =
  let quoted_args =
    config_args |> List.map ninja_quote_var |> String.concat " "
  in
  Format.fprintf ppf "builddir = %s\n" (escape_ninja_dollars cache_dir);
  Format.fprintf ppf "catala_doc = %s\n" (ninja_quote_var catala_doc_exe);
  Format.fprintf ppf "doc_args = %s\n\n" quoted_args;
  Format.fprintf ppf
    "rule doc_index\n\
    \  command = $catala_doc index $doc_args --out-file $out\n\
    \  restat = 1\n\
    \  description = [DOC] Indexing sources\n\n";
  Format.fprintf ppf
    "rule doc_parse\n\
    \  command = $catala_doc parse $doc_args --index $index --batch-file $batch\n\
    \  restat = 1\n\
    \  description = [DOC] Parsing $desc\n\n";
  Format.fprintf ppf
    "rule doc_merge\n\
    \  command = $catala_doc merge --meta-list $meta_list --out-file $out\n\
    \  restat = 1\n\
    \  description = [DOC] Merging modules & backlinks\n\n";
  Format.fprintf ppf
    "rule doc_emit\n\
    \  command = $catala_doc emit $doc_args --globals $globals --batch-file \
     $batch\n\
    \  description = [DOC] Emitting $desc\n\n";
  Format.fprintf ppf
    "rule doc_asset\n\
    \  command = $catala_doc copy $in $out\n\
    \  description = [DOC] Copying $in\n\n"

let write_lines_file path lines =
  Cache.write_string_if_changed path (String.concat "\n" lines ^ "\n")

let make_doc_entries ~cache_dir docs =
  List.map
    (fun (src, rel_posix, dest) ->
      let key = Digest.to_hex (Digest.string rel_posix) in
      {
        src;
        key;
        dest;
        ir = File.(cache_dir / (key ^ ".ir"));
        meta = File.(cache_dir / (key ^ ".meta"));
        pi = File.(cache_dir / (key ^ ".pageinfo"));
      })
    docs

let opt_file_dep ~src_dir opt =
  Option.bind opt (Index.resolve_existing_file ~src_dir) |> Option.to_list

let pp_batch_edges
    ppf
    ~cache_dir
    ~prefix
    ~rule
    ~var_name
    ~var_val
    ~extra_implicit
    ~batch_lines
    ~outs_of
    ~in_of
    ~desc_of
    batches =
  List.iteri
    (fun bi (batch_key, batch) ->
      let batch_path =
        File.(cache_dir / Printf.sprintf "%s_%s.batch" prefix batch_key)
      in
      write_lines_file batch_path (List.concat_map batch_lines batch);
      let outs = List.concat_map outs_of batch |> ninja_paths in
      let ins = List.map in_of batch |> ninja_paths in
      let implicit = batch_path :: extra_implicit |> ninja_paths in
      let desc =
        match batch with
        | [e] -> escape_ninja_dollars (desc_of e)
        | _ -> Printf.sprintf "batch %d (%d files)" (bi + 1) (List.length batch)
      in
      Format.fprintf ppf "build %s: %s %s | %s\n" outs rule ins implicit;
      Format.fprintf ppf "  %s = %s\n" var_name (ninja_quote_var var_val);
      Format.fprintf ppf "  batch = %s\n" (ninja_quote_var batch_path);
      Format.fprintf ppf "  desc = %s\n\n" desc)
    batches

let generate
    ~(cfg : Config.t)
    ~catala_doc_exe
    ~config_args
    ~cache_dir
    ~batch_size
    (ppf : Format.formatter) =
  Pipeline.check_src_dir cfg.src_dir;
  let (module B : Target.BACKEND) = Targets.select cfg.target in
  let out_dir = File.clean_path cfg.out_dir in
  let extra_ignored_dirs, extra_ignored_files = Pipeline.compute_ignored cfg in
  let docs, assets, all_sources =
    scan_sources ~cfg ~out_dir ~file_ext:B.file_ext ~extra_ignored_dirs
      ~extra_ignored_files
  in
  Cache.ensure_dir_safe cache_dir;
  let effective_glossary =
    Index.resolve_glossary_file ~src_dir:cfg.src_dir ~extra_ignored_dirs
      ~extra_ignored_files cfg.glossary
  in
  let index_stamp, parse_stamp, emit_stamp =
    write_stamps ~cfg ~cache_dir ~glossary_file:effective_glossary
      ~extra_ignored_dirs ~extra_ignored_files
  in
  let sources_list_path = File.(cache_dir / "sources.list") in
  let meta_list_path = File.(cache_dir / "meta.list") in
  let index_bin = File.(cache_dir / "index.bin") in
  let globals_bin = File.(cache_dir / "globals.bin") in
  let doc_entries = make_doc_entries ~cache_dir docs in
  (* Invalidate cached .pageinfo markers whose emitted output was deleted. *)
  List.iter
    (fun e ->
      if (not (Sys.file_exists e.dest)) && Stages.pageinfo_has_output e.pi then
        try Sys.remove e.pi with Sys_error _ -> ())
    doc_entries;
  let meta_files = List.map (fun e -> e.meta) doc_entries in
  write_lines_file sources_list_path all_sources;
  write_lines_file meta_list_path meta_files;
  Stages.write_plan ~cache_dir
    ~pageinfo_files:(List.map (fun e -> e.pi) doc_entries)
    ~asset_rel_paths:(List.map (fun (_, _, rel) -> rel) assets);
  pp_ninja_rules ppf ~cache_dir ~catala_doc_exe ~config_args;
  let index_deps =
    index_stamp
    :: sources_list_path
    :: opt_file_dep ~src_dir:cfg.src_dir effective_glossary
    @ resolve_git_deps ~src_dir:cfg.src_dir
  in
  Format.fprintf ppf "build %s: doc_index %s\n\n" (ninja_escape index_bin)
    (ninja_paths index_deps);
  let batches = partition_batches ~size:batch_size doc_entries in
  pp_batch_edges ppf ~cache_dir ~prefix:"parse" ~rule:"doc_parse"
    ~var_name:"index" ~var_val:index_bin
    ~extra_implicit:[index_bin; parse_stamp]
    ~batch_lines:(fun e -> [e.src; e.ir; e.meta])
    ~outs_of:(fun e -> [e.ir; e.meta])
    ~in_of:(fun e -> e.src)
    ~desc_of:(fun e -> e.src)
    batches;
  Format.fprintf ppf "build %s: doc_merge %s\n" (ninja_escape globals_bin)
    (ninja_paths (meta_list_path :: meta_files));
  Format.fprintf ppf "  meta_list = %s\n\n" (ninja_quote_var meta_list_path);
  pp_batch_edges ppf ~cache_dir ~prefix:"emit" ~rule:"doc_emit"
    ~var_name:"globals" ~var_val:globals_bin
    ~extra_implicit:
      (globals_bin :: emit_stamp :: opt_file_dep ~src_dir:cfg.src_dir cfg.css)
    ~batch_lines:(fun e -> [e.ir; e.dest; e.pi])
    ~outs_of:(fun e -> [e.pi])
    ~in_of:(fun e -> e.ir)
    ~desc_of:(fun e -> e.dest)
    batches;
  List.iter
    (fun (src, dest, _) ->
      Format.fprintf ppf "build %s: doc_asset %s\n" (ninja_escape dest)
        (ninja_escape src))
    assets;
  Format.pp_print_flush ppf ()
