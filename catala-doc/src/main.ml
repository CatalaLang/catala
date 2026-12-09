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
open Cmdliner

let global_flags =
  let debug =
    Arg.(value & flag & info ["d"; "debug"] ~doc:"Enable debug output.")
  in
  let color =
    Arg.(
      value
      & opt Cli.when_opt Global.Auto
      & info ["color"] ~docv:"WHEN"
          ~doc:"Colorize output (auto, always, never).")
  in
  let init debug color = ignore (Global.enforce_options ~debug ~color ()) in
  Term.(const init $ debug $ color)

let config_arg =
  Arg.(
    value
    & opt (some string) None
    & info ["c"; "config"] ~docv:"FILE"
        ~doc:"Path to $(b,docgen.toml) (auto-discovered if omitted).")

let target_arg =
  let targets_doc =
    Catala_doc.Targets.available
    |> List.map (Printf.sprintf "$(b,%s)")
    |> String.concat ", "
  in
  Arg.(
    value
    & opt (some string) None
    & info ["t"; "target"] ~docv:"TARGET"
        ~doc:(Printf.sprintf "Output target (%s)." targets_doc))

let src_arg =
  Arg.(
    value
    & opt (some string) None
    & info ["s"; "src"] ~docv:"DIR" ~doc:"Source directory to scan.")

let out_arg =
  Arg.(
    value
    & opt (some string) None
    & info ["o"; "out"] ~docv:"DIR" ~doc:"Output directory.")

let lang_arg =
  Arg.(
    value
    & opt (some string) None
    & info ["l"; "lang"] ~docv:"LANG"
        ~doc:"Default language for plain Markdown files (en, fr, pl).")

let css_arg =
  Arg.(
    value
    & opt (some string) None
    & info ["css"] ~docv:"FILE"
        ~doc:"Custom CSS file appended when using --target html.")

let strict_arg =
  Arg.(
    value
    & flag
    & info ["strict"]
        ~doc:
          "Fail on Catala parse errors or broken links before emitting \
           documentation.")

let clean_arg =
  Arg.(
    value
    & flag
    & info ["clean"]
        ~doc:"Remove stale generated files tracked in .catala-doc-manifest.")

let include_tests_arg =
  Arg.(
    value
    & flag
    & info ["include-tests"]
        ~doc:
          "Include Catala source files that only define #[test] scopes \
           (ignored by default).")

let batch_size_arg =
  Arg.(
    value
    & opt int 1
    & info ["batch-size"] ~docv:"N"
        ~doc:"Number of files per Ninja parse/emit job (default: 1).")

let jobs_arg =
  Arg.(
    value
    & opt (some int) None
    & info ["j"; "jobs"] ~docv:"N"
        ~doc:"Maximum number of parallel Ninja jobs (default: Ninja default).")

let load_cfg
    config_file
    target_opt
    src_opt
    out_opt
    lang_opt
    css_opt
    strict_flag
    clean_flag
    include_tests_flag =
  let base_cfg = Catala_doc.Config.load ?config_file () in
  {
    base_cfg with
    Catala_doc.Config.target = Option.value target_opt ~default:base_cfg.target;
    src_dir = Option.value src_opt ~default:base_cfg.src_dir;
    out_dir = Option.value out_opt ~default:base_cfg.out_dir;
    lang =
      (match lang_opt with
      | Some s -> (
        match Catala_doc.I18n.of_string s with
        | Some l -> Some l
        | None -> Message.error "Unknown language: %s (expected: en, fr, pl)" s)
      | None -> base_cfg.lang);
    css = (match css_opt with Some _ -> css_opt | None -> base_cfg.css);
    strict = strict_flag || base_cfg.strict;
    clean = clean_flag || base_cfg.clean;
    ignore_tests = (not include_tests_flag) && base_cfg.ignore_tests;
  }

let build_config_args
    config_file
    target_opt
    src_opt
    out_opt
    lang_opt
    css_opt
    strict_flag
    clean_flag
    include_tests_flag =
  let opt_pair flag = function Some v -> [flag; v] | None -> [] in
  let flag_if flag b = if b then [flag] else [] in
  let color_args =
    match Global.options.color with
    | Global.Always -> ["--color=always"]
    | Global.Never -> ["--color=never"]
    | Global.Auto -> []
  in
  let debug_args = if Global.options.debug then ["--debug"] else [] in
  color_args
  @ debug_args
  @ opt_pair "--config" config_file
  @ opt_pair "--target" target_opt
  @ opt_pair "--src" src_opt
  @ opt_pair "--out" out_opt
  @ opt_pair "--lang" lang_opt
  @ opt_pair "--css" css_opt
  @ flag_if "--strict" strict_flag
  @ flag_if "--clean" clean_flag
  @ flag_if "--include-tests" include_tests_flag

let common_cfg_term =
  Term.(
    const load_cfg
    $ config_arg
    $ target_arg
    $ src_arg
    $ out_arg
    $ lang_arg
    $ css_arg
    $ strict_arg
    $ clean_arg
    $ include_tests_arg)

let ninja_exec = try Sys.getenv "NINJA_BIN" with Not_found -> "ninja"

let run_ninja_file ~jobs ?(targets = []) nin_file =
  let args =
    ["-f"; nin_file]
    @ (match jobs with Some j -> ["-j"; string_of_int (max 1 j)] | None -> [])
    @ (if Global.options.debug then ["-v"] else [])
    @ targets
  in
  let cmdline = ninja_exec :: args in
  Message.debug "executing '%s'..." (String.concat " " cmdline);
  let env =
    Unix.environment ()
    |> Array.to_list
    |> List.filter (fun entry ->
        not (String.starts_with ~prefix:"NINJA_STATUS=" entry))
    |> fun rest -> Array.of_list (rest @ ["NINJA_STATUS=[%f/%t] "])
  in
  let r_fd, w_fd = Unix.pipe ~cloexec:true () in
  let pid =
    Fun.protect
      ~finally:(fun () -> try Unix.close w_fd with Unix.Unix_error _ -> ())
      (fun () ->
        try
          Unix.create_process_env ninja_exec (Array.of_list cmdline) env
            Unix.stdin w_fd Unix.stderr
        with Unix.Unix_error (Unix.ENOENT, _, _) ->
          (try Unix.close r_fd with Unix.Unix_error _ -> ());
          Message.error
            "Could not find @{<bold>%s@} in PATH. Install ninja or use \
             @{<cyan>catala-doc build@} for single-process execution."
            ninja_exec)
  in
  let ic = Unix.in_channel_of_descr r_fd in
  let isatty = Unix.isatty Unix.stdout in
  let ninja_count_re =
    Re.(
      compile
        (seq
           [
             bos;
             char '[';
             group (rep1 digit);
             char '/';
             group (rep1 digit);
             char ']';
           ]))
  in
  let rec drain () =
    match input_line ic with
    | exception End_of_file -> ()
    | raw_line ->
      let line = Catala_doc.Index.strip_cr raw_line in
      if line = "ninja: no work to do." then drain ()
      else (
        (if Global.options.debug then print_endline line
         else
           match Re.exec_opt ninja_count_re line with
           | None -> if isatty then print_endline line else prerr_endline line
           | Some gs ->
             if isatty then
               let count = int_of_string (Re.Group.get gs 1) in
               let total = int_of_string (Re.Group.get gs 2) in
               Message.print_percent "Generating docs..." count total);
        drain ())
  in
  drain ();
  close_in_noerr ic;
  let rec wait () =
    match Unix.waitpid [] pid with
    | _, Unix.WEXITED n ->
      flush stdout;
      n
    | _, (Unix.WSIGNALED n | Unix.WSTOPPED n) ->
      flush stdout;
      128 + abs n
    | exception Unix.Unix_error (Unix.EINTR, _, _) -> wait ()
  in
  wait ()

let resolved_executable_name () =
  try Unix.realpath Sys.executable_name
  with Unix.Unix_error _ | Sys_error _ -> Sys.executable_name

let canonical_path p =
  let cleaned = File.make_absolute p in
  try Unix.realpath cleaned with Unix.Unix_error _ | Sys_error _ -> cleaned

let default_build_dir () =
  match Sys.getenv_opt "CLERK_BUILD_DIR" with
  | Some d when String.trim d <> "" -> String.trim d
  | _ -> "_build"

let default_run
    _global
    config_file
    target_opt
    src_opt
    out_opt
    lang_opt
    css_opt
    strict_flag
    clean_flag
    include_tests_flag
    batch_size
    jobs =
  let cfg =
    load_cfg config_file target_opt src_opt out_opt lang_opt css_opt strict_flag
      clean_flag include_tests_flag
  in
  let config_args =
    build_config_args config_file target_opt src_opt out_opt lang_opt css_opt
      strict_flag clean_flag include_tests_flag
  in
  let cache_key =
    String.concat "\000"
      [canonical_path cfg.src_dir; canonical_path cfg.out_dir; cfg.target]
  in
  let cache_dir =
    File.(
      default_build_dir ()
      / "catala-doc"
      / Digest.to_hex (Digest.string cache_key))
  in
  Catala_doc.Cache.ensure_dir_safe cache_dir;
  let nin_file = File.(cache_dir / "doc.ninja") in
  let catala_doc_exe = resolved_executable_name () in
  File.with_formatter_of_file nin_file (fun ppf ->
      Catala_doc.Ninja.generate ~cfg ~catala_doc_exe ~config_args ~cache_dir
        ~batch_size ppf);
  if cfg.strict then
    let rc =
      run_ninja_file ~jobs ~targets:[File.(cache_dir / "globals.bin")] nin_file
    in
    if rc <> 0 then rc
    else (
      Catala_doc.Stages.check_strict_diagnostics ~cache_dir;
      let rc = run_ninja_file ~jobs nin_file in
      if rc <> 0 then rc
      else (
        Catala_doc.Stages.run_finalize ~cfg ~cache_dir;
        0))
  else
    let rc = run_ninja_file ~jobs nin_file in
    if rc <> 0 then rc
    else (
      Catala_doc.Stages.run_finalize ~cfg ~cache_dir;
      0)

let default_term =
  Term.(
    const default_run
    $ global_flags
    $ config_arg
    $ target_arg
    $ src_arg
    $ out_arg
    $ lang_arg
    $ css_arg
    $ strict_arg
    $ clean_arg
    $ include_tests_arg
    $ batch_size_arg
    $ jobs_arg)

let index_cmd =
  let out_file =
    Arg.(
      required
      & opt (some string) None
      & info ["out-file"] ~docv:"FILE" ~doc:"Path to write index.bin.")
  in
  let run _global cfg out_path =
    Catala_doc.Stages.run_index ~cfg ~out_path;
    0
  in
  Cmd.v
    (Cmd.info "index" ~docs:Manpage.s_none
       ~doc:"Stage 0: build project index cache.")
    Term.(const run $ global_flags $ common_cfg_term $ out_file)

let parse_cmd =
  let index_path =
    Arg.(
      required
      & opt (some string) None
      & info ["index"] ~docv:"FILE" ~doc:"Path to index.bin.")
  in
  let batch_file =
    Arg.(
      required
      & opt (some string) None
      & info ["batch-file"] ~docv:"FILE"
          ~doc:"Path to parse batch file (src, ir, meta triples).")
  in
  let run _global cfg index_path batch_file =
    Catala_doc.Stages.run_parse ~cfg ~index_path ~batch_file;
    0
  in
  Cmd.v
    (Cmd.info "parse" ~docs:Manpage.s_none
       ~doc:"Stage 1: parse source batch to IR and metadata.")
    Term.(const run $ global_flags $ common_cfg_term $ index_path $ batch_file)

let merge_cmd =
  let meta_list_file =
    Arg.(
      required
      & opt (some string) None
      & info ["meta-list"] ~docv:"FILE"
          ~doc:"Path to file listing all *.meta paths.")
  in
  let out_path =
    Arg.(
      required
      & opt (some string) None
      & info ["out-file"] ~docv:"FILE" ~doc:"Path to write globals.bin.")
  in
  let run _global meta_list_file out_path =
    Catala_doc.Stages.run_merge ~meta_list_file ~out_path;
    0
  in
  Cmd.v
    (Cmd.info "merge" ~docs:Manpage.s_none
       ~doc:"Stage 2: merge module index, backlinks, and diagnostics.")
    Term.(const run $ global_flags $ meta_list_file $ out_path)

let emit_cmd =
  let globals_path =
    Arg.(
      required
      & opt (some string) None
      & info ["globals"] ~docv:"FILE" ~doc:"Path to globals.bin.")
  in
  let batch_file =
    Arg.(
      required
      & opt (some string) None
      & info ["batch-file"] ~docv:"FILE"
          ~doc:"Path to emit batch file (ir, dest, pageinfo triples).")
  in
  let run _global cfg globals_path batch_file =
    Catala_doc.Stages.run_emit ~cfg ~globals_path ~batch_file;
    0
  in
  Cmd.v
    (Cmd.info "emit" ~docs:Manpage.s_none
       ~doc:"Stage 3: emit target output for an IR batch.")
    Term.(
      const run $ global_flags $ common_cfg_term $ globals_path $ batch_file)

let finalize_cmd =
  let cache_dir =
    Arg.(
      required
      & opt (some string) None
      & info ["cache-dir"] ~docv:"DIR"
          ~doc:"Path to catala-doc cache directory.")
  in
  let run _global cfg cache_dir =
    Catala_doc.Stages.run_finalize ~cfg ~cache_dir;
    0
  in
  Cmd.v
    (Cmd.info "finalize" ~docs:Manpage.s_none
       ~doc:
         "Stage 4: finalize site artifacts, clean manifest, run hooks, report \
          diagnostics.")
    Term.(const run $ global_flags $ common_cfg_term $ cache_dir)

let copy_cmd =
  let src = Arg.(required & pos 0 (some string) None & info [] ~docv:"SRC") in
  let dst = Arg.(required & pos 1 (some string) None & info [] ~docv:"DST") in
  let run _global src dst =
    Catala_doc.Cache.ensure_dir_safe (File.dirname dst);
    File.copy ~src ~dst;
    0
  in
  Cmd.v
    (Cmd.info "copy" ~docs:Manpage.s_none
       ~doc:"Copy a static asset creating parent dirs.")
    Term.(const run $ global_flags $ src $ dst)

let ninja_cmd =
  let cache_dir =
    Arg.(
      required
      & opt (some string) None
      & info ["cache-dir"] ~docv:"DIR"
          ~doc:"Path to catala-doc cache directory.")
  in
  let self_exe =
    Arg.(
      value
      & opt (some string) None
      & info ["self-exe"] ~docv:"EXE"
          ~doc:"Path to catala-doc executable to embed in Ninja rules.")
  in
  let run
      _global
      config_file
      target_opt
      src_opt
      out_opt
      lang_opt
      css_opt
      strict_flag
      clean_flag
      include_tests_flag
      cache_dir
      batch_size
      self_exe =
    let cfg =
      load_cfg config_file target_opt src_opt out_opt lang_opt css_opt
        strict_flag clean_flag include_tests_flag
    in
    let config_args =
      build_config_args config_file target_opt src_opt out_opt lang_opt css_opt
        strict_flag clean_flag include_tests_flag
    in
    let catala_doc_exe =
      match self_exe with Some e -> e | None -> resolved_executable_name ()
    in
    Catala_doc.Ninja.generate ~cfg ~catala_doc_exe ~config_args ~cache_dir
      ~batch_size Format.std_formatter;
    0
  in
  Cmd.v
    (Cmd.info "ninja"
       ~doc:"Generate a Ninja build file for parallel staged documentation.")
    Term.(
      const run
      $ global_flags
      $ config_arg
      $ target_arg
      $ src_arg
      $ out_arg
      $ lang_arg
      $ css_arg
      $ strict_arg
      $ clean_arg
      $ include_tests_arg
      $ cache_dir
      $ batch_size_arg
      $ self_exe)

let build_cmd =
  let run _global cfg =
    Catala_doc.Pipeline.run cfg;
    0
  in
  Cmd.v
    (Cmd.info "build"
       ~doc:"Run documentation generation in-process (single-threaded).")
    Term.(const run $ global_flags $ common_cfg_term)

let main_cmd =
  let info =
    Cmd.info "catala-doc"
      ~doc:
        "Multi-target documentation generator for Catala projects (runs in \
         parallel via Ninja by default)."
  in
  Cmd.group ~default:default_term info
    [
      build_cmd;
      ninja_cmd;
      index_cmd;
      parse_cmd;
      merge_cmd;
      emit_cmd;
      finalize_cmd;
      copy_cmd;
    ]

let () =
  try
    let code = Cmd.eval' ~catch:false main_cmd in
    exit code
  with
  | Message.CompilerError content ->
    let bt = Printexc.get_raw_backtrace () in
    Message.Content.emit content Error;
    if Global.options.debug then Printexc.print_raw_backtrace stderr bt;
    exit Cmd.Exit.some_error
  | Message.CompilerErrors contents ->
    let bt = Printexc.get_raw_backtrace () in
    Message.Content.emit_n contents Error;
    if Global.options.debug then Printexc.print_raw_backtrace stderr bt;
    exit Cmd.Exit.some_error
  | Cli.Exit_with n -> exit n
