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

type ir_record = { label : string; doc_opt : Doc_ir.document option }

type plan_record = {
  pageinfo_files : string list;
  asset_rel_paths : string list;
}

module Index_cache = Cache.Make (struct
  type t = Index.serializable

  let tag = "index"
end)

module Ir_cache = Cache.Make (struct
  type t = ir_record

  let tag = "ir"
end)

module Meta_cache = Cache.Make (struct
  type t = Pipeline.doc_meta

  let tag = "meta"
end)

module Globals_cache = Cache.Make (struct
  type t = Pipeline.merged_globals

  let tag = "globals"
end)

module Pageinfo_cache = Cache.Make (struct
  type t = Metadata_json.page_entry option

  let tag = "pageinfo"
end)

module Plan_cache = Cache.Make (struct
  type t = plan_record

  let tag = "plan"
end)

let run_index ~(cfg : Config.t) ~out_path =
  Pipeline.check_src_dir cfg.src_dir;
  let extra_ignored_dirs, extra_ignored_files = Pipeline.compute_ignored cfg in
  let index =
    Index.build ~src_dir:cfg.src_dir ~glossary_file:cfg.glossary
      ~extra_ignored_dirs ~extra_ignored_files ()
  in
  Index_cache.write_if_changed out_path (Index.to_serializable index)

let read_lines_file path =
  File.contents path
  |> String.split_on_char '\n'
  |> List.filter (fun l -> l <> "")

let read_triples_file path =
  let rec group acc = function
    | [] -> List.rev acc
    | a :: b :: c :: rest -> group ((a, b, c) :: acc) rest
    | _ -> Message.error "Malformed batch file: %s" path
  in
  group [] (read_lines_file path)

let parse_one
    ~(cfg : Config.t)
    ~index
    ~detected_lang
    ~src_root
    ~options
    (src_file, ir_out, meta_out) =
  let on_broken_link, get_broken = Pipeline.make_broken_link_collector () in
  let current_slug = Pipeline.compute_slug ~src_root src_file in
  let doc_opt =
    Compiler.parse_to_ir ~options ~index ~on_broken_link ~src_dir:cfg.src_dir
      ~current_slug ~strict:cfg.strict ~ignore_tests:cfg.ignore_tests src_file
  in
  let label = Index.extract_base_stem (File.basename src_file) in
  let meta_rec =
    Pipeline.meta_of_doc ~detected_lang ~label ~broken_links:(get_broken ())
      doc_opt
  in
  Ir_cache.write_if_changed ir_out { label; doc_opt };
  Meta_cache.write_if_changed meta_out meta_rec

let run_parse ~(cfg : Config.t) ~index_path ~batch_file =
  let index = Index.of_serializable (Index_cache.read index_path) in
  let detected_lang = Index.detected_lang index in
  let src_root = File.clean_path cfg.src_dir in
  let options = Pipeline.make_transform_options ?detected_lang cfg in
  List.iter
    (parse_one ~cfg ~index ~detected_lang ~src_root ~options)
    (read_triples_file batch_file)

let run_merge ~meta_list_file ~out_path =
  read_lines_file meta_list_file
  |> List.map Meta_cache.read
  |> Pipeline.merge_metas
  |> Globals_cache.write_if_changed out_path

let check_strict_diagnostics ~cache_dir =
  let globals = Globals_cache.read File.(cache_dir / "globals.bin") in
  Pipeline.report_diagnostics ~strict:true ~ambiguous:[]
    ~broken_links:globals.broken_links

let run_emit ~(cfg : Config.t) ~globals_path ~batch_file =
  let backend = Targets.select cfg.target in
  let out_dir = File.clean_path cfg.out_dir in
  let globals = Globals_cache.read globals_path in
  let modules = String.Map.of_seq (List.to_seq globals.modules) in
  let backlinks = String.Map.of_seq (List.to_seq globals.backlinks) in
  let ctx = Pipeline.make_context ?detected_lang:globals.detected_lang cfg in
  List.iter
    (fun (ir_in, dest_out, pageinfo_out) ->
      let ir = Ir_cache.read ir_in in
      match ir.doc_opt with
      | None -> Pageinfo_cache.write pageinfo_out None
      | Some doc ->
        let doc = Pipeline.apply_globals ~modules ~backlinks doc in
        let entry =
          Pipeline.emit_doc ~backend ~ctx ~out_dir ~dest:dest_out
            ~label:ir.label doc
        in
        Pageinfo_cache.write pageinfo_out (Some entry))
    (read_triples_file batch_file)

let run_finalize ~(cfg : Config.t) ~cache_dir =
  let backend = Targets.select cfg.target in
  let plan = Plan_cache.read File.(cache_dir / "plan.bin") in
  let index =
    Index.of_serializable (Index_cache.read File.(cache_dir / "index.bin"))
  in
  let globals = Globals_cache.read File.(cache_dir / "globals.bin") in
  let ctx =
    Pipeline.make_context ?detected_lang:(Index.detected_lang index) cfg
  in
  let out_dir = File.clean_path cfg.out_dir in
  let current_files, generated_pages, metadata_entries =
    List.fold_left
      (fun (files, pages, entries) pi_path ->
        match Pageinfo_cache.read pi_path with
        | None -> files, pages, entries
        | Some entry ->
          ( String.Set.add entry.page.rel_path files,
            entry.page :: pages,
            entry :: entries ))
      (String.Set.of_list plan.asset_rel_paths, [], [])
      plan.pageinfo_files
  in
  Pipeline.finalize ~cfg ~backend ~ctx ~out_dir ~current_files ~generated_pages
    ~metadata_entries
    ~doc_count:(List.length generated_pages)
    ~asset_count:(List.length plan.asset_rel_paths)
    ~ambiguous:(Index.ambiguous_names index)
    ~broken_links:globals.broken_links

let write_plan ~cache_dir ~pageinfo_files ~asset_rel_paths =
  Plan_cache.write
    File.(cache_dir / "plan.bin")
    { pageinfo_files; asset_rel_paths }

let pageinfo_has_output pi_path =
  Sys.file_exists pi_path
  &&
    try Option.is_some (Pageinfo_cache.read pi_path)
    with Failure _ | Sys_error _ -> false
