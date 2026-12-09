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
  detected_lang : I18n.lang option;
  page_title : (string * string) option;
  module_binding : (string * string) option;
  usage_links : (string * string * string option) list;
  outgoing_links : (string * string) list;
  broken_links : Index.broken_link list;
}

type merged_globals = {
  detected_lang : I18n.lang option;
  modules : (string * string) list;
  backlinks : (string * Doc_ir.backlink list) list;
  broken_links : Index.broken_link list;
}

let manifest_filename = ".catala-doc-manifest"

let resolve_default_lang ?detected_lang (cfg : Config.t) =
  match cfg.lang with
  | Some l -> l
  | None -> Option.value detected_lang ~default:`En

let check_src_dir src_dir =
  if not (Sys.file_exists src_dir && Sys.is_directory src_dir) then
    Message.error "Source directory not found: %s" src_dir

let compute_ignored (cfg : Config.t) =
  let src_abs = File.make_absolute cfg.src_dir in
  let out_abs = File.make_absolute cfg.out_dir in
  let rel_out = File.remove_prefix src_abs out_abs in
  let out_ignored_dirs =
    if rel_out = out_abs || rel_out = "." || rel_out = "" then []
    else [Index.normalize_slashes rel_out]
  in
  out_ignored_dirs @ cfg.extra_ignored_dirs, cfg.extra_ignored_files

let load_custom_css (cfg : Config.t) =
  Option.map
    (fun css_path ->
      match Index.resolve_existing_file ~src_dir:cfg.src_dir css_path with
      | Some resolved -> File.contents resolved
      | None -> Message.error "Custom CSS file not found: %s" css_path)
    cfg.css

let make_i18n (cfg : Config.t) =
  I18n.create ~i18n:cfg.i18n_overrides ~status:cfg.status_aliases
    ~status_colors:cfg.status_colors

let make_transform_options ?detected_lang (cfg : Config.t) : Transform.options =
  {
    Transform.default_lang = resolve_default_lang ?detected_lang cfg;
    i18n = make_i18n cfg;
    tooltip_icons = cfg.icons;
    glossary_file = cfg.glossary;
  }

let make_context ?detected_lang (cfg : Config.t) : Target.context =
  {
    Target.repo = cfg.repo;
    lang = resolve_default_lang ?detected_lang cfg;
    i18n = make_i18n cfg;
    custom_css = load_custom_css cfg;
    admonition_icons =
      cfg.admonition_icons
      |> List.to_seq
      |> Seq.map (fun (k, v) -> I18n.casefold k, v)
      |> String.Map.of_seq;
  }

let out_path ~out_dir ~rel_dir name =
  if rel_dir = "" || rel_dir = "." then File.(out_dir / name)
  else File.(out_dir / rel_dir / name)

module Broken_link_set = Set.Make (struct
  type t = Index.broken_link

  let compare = Stdlib.compare
end)

let check_dest_unique dest_owners ~src ~dest =
  let key = Index.normalize_slashes (File.clean_path dest) in
  match String.Map.find_opt key dest_owners with
  | Some prev ->
    Message.error
      "Output path collision: both %s and %s map to %s (rename one of the \
       files or ignore it in docgen.toml)"
      prev src dest
  | None -> String.Map.add key src dest_owners

let make_broken_link_collector () =
  let state = ref (Broken_link_set.empty, []) in
  let add bl =
    let seen, acc = !state in
    if not (Broken_link_set.mem bl seen) then
      state := Broken_link_set.add bl seen, bl :: acc
  in
  let get () = List.rev (snd !state) in
  add, get

let compute_slug ~src_root file =
  let rel = Index.rel_posix ~dir:src_root file in
  let rel_dir = File.dirname rel in
  let stem = Index.extract_base_stem (File.basename file) in
  Index.make_slug ~rel_dir ~stem

let resolve_doc_usages ~modules (doc : Doc_ir.document) =
  let usages =
    List.map
      (fun (u : Doc_ir.usage) ->
        match String.Map.find_opt u.module_name modules with
        | Some slug -> { u with Doc_ir.target_slug = Some slug }
        | None -> u)
      doc.usages
  in
  { doc with Doc_ir.usages }

let is_external_or_anchor s =
  s = "" || Target.is_external_url s || Target.is_anchor s

let internal_edge ~src_slug = function
  | Some tgt when (not (is_external_or_anchor tgt)) && tgt <> src_slug ->
    Some (src_slug, tgt)
  | _ -> None

let collect_outgoing_links (doc : Doc_ir.document) =
  let step_inline acc = function
    | Doc_ir.Link
        { target = Doc_ir.Internal_page { slug; _ }; is_embed = false; _ }
      when slug <> doc.current_slug ->
      String.Set.add slug acc
    | _ -> acc
  in
  let rec step_block acc = function
    | Doc_ir.Prose inlines -> List.fold_left step_inline acc inlines
    | Doc_ir.Admonition { body; _ } -> List.fold_left step_block acc body
    | Doc_ir.Include (Doc_ir.Catala_include { target_slug; _ })
      when (not (is_external_or_anchor target_slug))
           && target_slug <> doc.current_slug ->
      String.Set.add target_slug acc
    | _ -> acc
  in
  List.fold_left step_block String.Set.empty doc.blocks
  |> String.Set.elements
  |> List.map (fun tgt -> doc.current_slug, tgt)

let meta_of_doc ~detected_lang ~label ~broken_links = function
  | None ->
    {
      detected_lang;
      page_title = None;
      module_binding = None;
      usage_links = [];
      outgoing_links = [];
      broken_links = [];
    }
  | Some (doc : Doc_ir.document) ->
    {
      detected_lang;
      page_title = Some (doc.current_slug, Option.value doc.title ~default:label);
      module_binding = Option.map (fun m -> m, doc.current_slug) doc.module_name;
      usage_links =
        List.map
          (fun (u : Doc_ir.usage) ->
            doc.current_slug, u.module_name, u.target_slug)
          doc.usages;
      outgoing_links = collect_outgoing_links doc;
      broken_links;
    }

let invert_backlinks ~page_titles edges =
  let sets =
    List.fold_left
      (fun acc (src_slug, tgt_slug) ->
        let existing =
          String.Map.find_opt tgt_slug acc
          |> Option.value ~default:String.Set.empty
        in
        String.Map.add tgt_slug (String.Set.add src_slug existing) acc)
      String.Map.empty edges
  in
  String.Map.bindings sets
  |> List.map (fun (tgt, set) ->
      let resolved =
        String.Set.elements set
        |> List.map (fun slug ->
            let title =
              String.Map.find_opt slug page_titles
              |> Option.value ~default:(File.basename slug)
            in
            { Doc_ir.slug; title })
      in
      tgt, resolved)

let merge_metas (metas : doc_meta list) : merged_globals =
  let mod_map, title_map, _, broken_rev =
    List.fold_left
      (fun (mods, titles, seen_bl, bl_rev) (m : doc_meta) ->
        let seen_bl, bl_rev =
          List.fold_left
            (fun (seen, acc) bl ->
              if Broken_link_set.mem bl seen then seen, acc
              else Broken_link_set.add bl seen, bl :: acc)
            (seen_bl, bl_rev) m.broken_links
        in
        let titles =
          match m.page_title with
          | Some (slug, title) -> String.Map.add slug title titles
          | None -> titles
        in
        let mods =
          match m.module_binding with
          | Some (mod_name, slug) when not (String.Map.mem mod_name mods) ->
            String.Map.add mod_name slug mods
          | _ -> mods
        in
        mods, titles, seen_bl, bl_rev)
      (String.Map.empty, String.Map.empty, Broken_link_set.empty, [])
      metas
  in
  let usage_edges =
    List.concat_map (fun (m : doc_meta) -> m.usage_links) metas
    |> List.filter_map (fun (src_slug, mod_name, fallback) ->
        let tgt_opt =
          match String.Map.find_opt mod_name mod_map with
          | Some _ as hit -> hit
          | None -> fallback
        in
        internal_edge ~src_slug tgt_opt)
  in
  let all_edges =
    List.concat_map (fun (m : doc_meta) -> m.outgoing_links) metas @ usage_edges
  in
  {
    detected_lang = List.find_map (fun (m : doc_meta) -> m.detected_lang) metas;
    modules = String.Map.bindings mod_map;
    backlinks = invert_backlinks ~page_titles:title_map all_edges;
    broken_links = List.rev broken_rev;
  }

let apply_globals ~modules ~backlinks (doc : Doc_ir.document) =
  let doc = resolve_doc_usages ~modules doc in
  let bl =
    String.Map.find_opt doc.current_slug backlinks |> Option.value ~default:[]
  in
  { doc with Doc_ir.backlinks = bl }

let rec prune_empty_parents ~stop_at dir =
  if dir <> stop_at && String.starts_with ~prefix:stop_at dir then
    match Sys.readdir dir with
    | [||] -> (
      try
        Unix.rmdir dir;
        prune_empty_parents ~stop_at (File.dirname dir)
      with Unix.Unix_error _ | Sys_error _ -> ())
    | _ -> ()
    | exception Sys_error _ -> ()

let is_safe_manifest_entry rel =
  let norm = Index.normalize_slashes rel in
  Filename.is_relative rel
  && not
       (String.split_on_char '/' norm
       |> List.exists (fun seg -> seg = "" || seg = "." || seg = ".."))

let clean_stale_files ~out_dir ~current_files =
  let manifest_path = File.(out_dir / manifest_filename) in
  if not (File.exists manifest_path) then 0
  else
    let prev_files =
      try
        File.contents manifest_path
        |> String.split_on_char '\n'
        |> List.filter_map (fun line ->
            let s = String.trim line in
            if is_safe_manifest_entry s then Some s else None)
      with Sys_error _ -> []
    in
    List.fold_left
      (fun removed rel ->
        if String.Set.mem rel current_files then removed
        else
          let full = File.(out_dir / rel) in
          if not (File.exists full) then removed
          else (
            File.remove full;
            prune_empty_parents ~stop_at:out_dir (File.dirname full);
            Message.debug "  [CLEAN] %s" full;
            removed + 1))
      0 prev_files

let write_manifest ~out_dir ~current_files =
  File.ensure_dir out_dir;
  let manifest_path = File.(out_dir / manifest_filename) in
  let lines = String.Set.elements current_files in
  File.with_out_channel ~bin:false manifest_path (fun oc ->
      List.iter
        (fun line ->
          output_string oc line;
          output_char oc '\n')
        lines)

let extract_page_info ~rel_path ~label (doc_opt : Doc_ir.document option) :
    Target.page_info =
  match doc_opt with
  | None ->
    { Target.rel_path; label; title = label; headings = []; excerpt = "" }
  | Some doc ->
    let rec inline_text = function
      | Doc_ir.Text s | Doc_ir.Code_span s -> s
      | Doc_ir.Code_fence _ | Doc_ir.Toc -> ""
      | Doc_ir.Link { label = []; target; _ } ->
        Doc_ir.default_link_label target
      | Doc_ir.Link { label = l; _ } ->
        List.map inline_text l |> String.concat ""
      | Doc_ir.Image { alt; _ } -> alt
      | Doc_ir.Abbr { term; _ } -> term
    in
    let excerpt_buf = Buffer.create 160 in
    let headings_rev =
      List.fold_left
        (fun headings -> function
          | Doc_ir.Heading { title; _ } -> title :: headings
          | Doc_ir.Prose inlines when Buffer.length excerpt_buf < 240 ->
            let txt =
              inlines
              |> List.map inline_text
              |> String.concat ""
              |> String.split_on_char '\n'
              |> List.map String.trim
              |> List.filter (fun l ->
                  l <> "" && not (String.starts_with ~prefix:"#" l))
              |> String.concat " "
            in
            if txt <> "" then (
              if Buffer.length excerpt_buf > 0 then
                Buffer.add_char excerpt_buf ' ';
              Buffer.add_string excerpt_buf txt);
            headings
          | _ -> headings)
        [] doc.blocks
    in
    let raw_excerpt = Buffer.contents excerpt_buf |> String.trim in
    let excerpt = I18n.truncate_utf8 ~max_chars:180 raw_excerpt in
    {
      Target.rel_path;
      label;
      title = Option.value doc.title ~default:label;
      headings = List.rev headings_rev;
      excerpt;
    }

let emit_doc
    ~backend:(module B : Target.BACKEND)
    ~ctx
    ~out_dir
    ~dest
    ~label
    (doc : Doc_ir.document) =
  let output = B.emit ~ctx doc in
  Cache.ensure_dir_safe (File.dirname dest);
  File.with_out_channel ~bin:false dest (fun oc -> output_string oc output);
  let rel_dest = Index.rel_posix ~dir:out_dir dest in
  let page_info = extract_page_info ~rel_path:rel_dest ~label (Some doc) in
  Metadata_json.entry_of_page ~page:page_info (Some doc)

let pp_ambiguous ppf ambiguous =
  Format.fprintf ppf "%d ambiguous page name(s) detected:@,%a"
    (List.length ambiguous)
    (Format.pp_print_list ~pp_sep:Format.pp_print_cut
       (fun ppf (name, shadowed, winner) ->
         Format.fprintf ppf
           "  - '%s' is ambiguous: %s, %s (links resolve to %s)" name shadowed
           winner winner))
    ambiguous

let pp_broken_links ppf broken_links =
  Format.fprintf ppf "%d broken link(s) detected:@,%a"
    (List.length broken_links)
    (Format.pp_print_list ~pp_sep:Format.pp_print_cut
       (fun ppf ({ src_file; line; target } : Index.broken_link) ->
         match src_file, line with
         | Some file, Some l ->
           Format.fprintf ppf "  - %s:%d: unresolved target '%s'" file l target
         | Some file, None ->
           Format.fprintf ppf "  - %s: unresolved target '%s'" file target
         | None, _ -> Format.fprintf ppf "  - Unresolved target: '%s'" target))
    broken_links

let report_diagnostics ~strict ~ambiguous ~broken_links =
  if ambiguous <> [] then Message.debug "@[<v>%a@]" pp_ambiguous ambiguous;
  if broken_links <> [] then
    if strict then
      Message.error "@[<v>%a@,@,Documentation generation aborted (--strict).@]"
        pp_broken_links broken_links
    else Message.warning "@[<v>%a@]" pp_broken_links broken_links

let run_post_hook ~(cfg : Config.t) ~out_dir ~metadata_path_opt cmd =
  let overrides =
    [
      "CATALA_DOC_SRC_DIR", cfg.src_dir;
      "CATALA_DOC_OUT_DIR", out_dir;
      "CATALA_DOC_TARGET", cfg.target;
    ]
    @
    match metadata_path_opt with
    | Some p -> ["CATALA_DOC_METADATA", p]
    | None -> []
  in
  let override_keys = List.map fst overrides in
  let base_env =
    Unix.environment ()
    |> Array.to_list
    |> List.filter (fun entry ->
        match String.index_opt entry '=' with
        | None -> true
        | Some idx -> not (List.mem (String.sub entry 0 idx) override_keys))
  in
  let env =
    base_env @ List.map (fun (k, v) -> k ^ "=" ^ v) overrides |> Array.of_list
  in
  Message.debug "  [HOOK]  %s" cmd;
  let shell, shell_argv =
    if Sys.win32 then
      let sh = Sys.getenv_opt "COMSPEC" |> Option.value ~default:"cmd.exe" in
      sh, [| sh; "/c"; cmd |]
    else "/bin/sh", [| "/bin/sh"; "-c"; cmd |]
  in
  let pid =
    Unix.create_process_env shell shell_argv env Unix.stdin Unix.stdout
      Unix.stderr
  in
  let rec wait () =
    try snd (Unix.waitpid [] pid)
    with Unix.Unix_error (Unix.EINTR, _, _) -> wait ()
  in
  match wait () with
  | Unix.WEXITED 0 -> ()
  | Unix.WEXITED rc -> Message.error "Post-hook failed (exit %d): %s" rc cmd
  | Unix.WSIGNALED s -> Message.error "Post-hook killed by signal %d: %s" s cmd
  | Unix.WSTOPPED s -> Message.error "Post-hook stopped by signal %d: %s" s cmd

let finalize
    ~(cfg : Config.t)
    ~backend:(module B : Target.BACKEND)
    ~ctx
    ~out_dir
    ~current_files
    ~generated_pages
    ~metadata_entries
    ~doc_count
    ~asset_count
    ~ambiguous
    ~broken_links =
  let extra_generated = B.finalize ~ctx ~out_dir ~pages:generated_pages in
  let current_files =
    List.fold_left
      (fun acc rel -> String.Set.add (Index.normalize_slashes rel) acc)
      current_files extra_generated
  in
  let current_files, metadata_path_opt =
    if cfg.export_metadata || cfg.post_hooks <> [] then
      let meta_file =
        Metadata_json.write ~target:cfg.target ~src_dir:cfg.src_dir ~out_dir
          ~pages:metadata_entries
      in
      String.Set.add meta_file current_files, Some File.(out_dir / meta_file)
    else current_files, None
  in
  let removed_count =
    if cfg.clean then clean_stale_files ~out_dir ~current_files else 0
  in
  write_manifest ~out_dir ~current_files;
  List.iter (run_post_hook ~cfg ~out_dir ~metadata_path_opt) cfg.post_hooks;
  let cleaned =
    if removed_count > 0 then
      Printf.sprintf " (cleaned %d stale file(s))" removed_count
    else ""
  in
  Message.result "Generated %d doc(s) and %d asset(s)%s in %s (target: %s)"
    doc_count asset_count cleaned cfg.out_dir cfg.target;
  report_diagnostics ~strict:cfg.strict ~ambiguous ~broken_links

type parsed_doc = {
  src : File.t;
  dest : File.t;
  label : string;
  doc : Doc_ir.document;
}

let parse_sources
    ~(cfg : Config.t)
    ~index
    ~detected_lang
    ~options
    ~file_ext
    ~out_dir
    ~extra_ignored_dirs
    ~extra_ignored_files =
  let docs, metas, assets, _ =
    Index.fold_files ~src_dir:cfg.src_dir ~extra_ignored_dirs
      ~extra_ignored_files
      (fun (docs, metas, assets, dest_owners) ~rel_dir ~filename ~full_path ->
        match Compiler.classify_file full_path with
        | Compiler.Catala | Compiler.Markdown -> (
          let label = Index.extract_base_stem filename in
          let current_slug = Index.make_slug ~rel_dir ~stem:label in
          let on_broken_link, get_broken = make_broken_link_collector () in
          let doc_opt =
            Compiler.parse_to_ir ~options ~index ~on_broken_link
              ~src_dir:cfg.src_dir ~current_slug ~strict:cfg.strict
              ~ignore_tests:cfg.ignore_tests full_path
          in
          let metas =
            meta_of_doc ~detected_lang ~label ~broken_links:(get_broken ())
              doc_opt
            :: metas
          in
          match doc_opt with
          | None -> docs, metas, assets, dest_owners
          | Some doc ->
            let dest = out_path ~out_dir ~rel_dir (label ^ file_ext) in
            let dest_owners =
              check_dest_unique dest_owners ~src:full_path ~dest
            in
            ( { src = full_path; dest; label; doc } :: docs,
              metas,
              assets,
              dest_owners ))
        | Compiler.Asset ->
          let dest = out_path ~out_dir ~rel_dir filename in
          let dest_owners =
            check_dest_unique dest_owners ~src:full_path ~dest
          in
          docs, metas, (full_path, dest) :: assets, dest_owners)
      ([], [], [], String.Map.empty)
  in
  List.rev docs, List.rev metas, List.rev assets

let emit_outputs ~backend ~ctx ~out_dir ~assets docs =
  let current_files =
    List.fold_left
      (fun acc (src, dest) ->
        File.ensure_dir (File.dirname dest);
        File.copy ~src ~dst:dest;
        Message.debug "  [ASSET] %s -> %s" src dest;
        let rel = Index.rel_posix ~dir:out_dir dest in
        String.Set.add rel acc)
      String.Set.empty assets
  in
  List.fold_left
    (fun (files, pages, meta) { src; dest; label; doc } ->
      let entry = emit_doc ~backend ~ctx ~out_dir ~dest ~label doc in
      Message.debug "  [DOC]   %s -> %s" src dest;
      ( String.Set.add entry.page.rel_path files,
        entry.page :: pages,
        entry :: meta ))
    (current_files, [], []) docs

let run (cfg : Config.t) =
  let src_dir = cfg.src_dir in
  check_src_dir src_dir;
  let ((module B : Target.BACKEND) as backend) = Targets.select cfg.target in
  let out_dir = File.clean_path cfg.out_dir in
  let extra_ignored_dirs, extra_ignored_files = compute_ignored cfg in
  (* Stage 0: Index. *)
  let index =
    Index.build ~src_dir ~glossary_file:cfg.glossary ~extra_ignored_dirs
      ~extra_ignored_files ()
  in
  let detected_lang = Index.detected_lang index in
  let ctx = make_context ?detected_lang cfg in
  let options = make_transform_options ?detected_lang cfg in
  (* Stage 1: Parse. *)
  let docs, metas, assets =
    parse_sources ~cfg ~index ~detected_lang ~options ~file_ext:B.file_ext
      ~out_dir ~extra_ignored_dirs ~extra_ignored_files
  in
  (* Stage 2: Merge. *)
  let globals = merge_metas metas in
  let ambiguous = Index.ambiguous_names index in
  if cfg.strict && globals.broken_links <> [] then
    report_diagnostics ~strict:true ~ambiguous
      ~broken_links:globals.broken_links
  else
    let modules = String.Map.of_seq (List.to_seq globals.modules) in
    let backlinks = String.Map.of_seq (List.to_seq globals.backlinks) in
    let merged_docs =
      List.map
        (fun pd -> { pd with doc = apply_globals ~modules ~backlinks pd.doc })
        docs
    in
    (* Stage 3: Emit. *)
    let current_files, generated_pages, metadata_entries =
      emit_outputs ~backend ~ctx ~out_dir ~assets merged_docs
    in
    (* Stage 4: Finalize. *)
    finalize ~cfg ~backend ~ctx ~out_dir ~current_files ~generated_pages
      ~metadata_entries ~doc_count:(List.length merged_docs)
      ~asset_count:(List.length assets) ~ambiguous
      ~broken_links:globals.broken_links
