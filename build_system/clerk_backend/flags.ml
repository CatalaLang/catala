(* This file is part of the Catala build system, a specification language for
   tax and social benefits computation rules. Copyright (C) 2020-2025 Inria,
   contributors: Denis Merigoux <denis.merigoux@inria.fr>, Emile Rolley
   <emile.rolley@tuta.io>, Louis Gesbert <louis.gesbert@inria.fr>

   Licensed under the Apache License, Version 2.0 (the "License"); you may not
   use this file except in compliance with the License. You may obtain a copy of
   the License at

   http://www.apache.org/licenses/LICENSE-2.0

   Unless required by applicable law or agreed to in writing, software
   distributed under the License is distributed on an "AS IS" BASIS, WITHOUT
   WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied. See the
   License for the specific language governing permissions and limitations under
   the License. *)

open Ninja_utils
open Clerk_utils
open Catala_utils

let includes ?name:backend include_dirs =
  List.fold_right
    (fun dir flags ->
      if Filename.is_relative dir then
        "-I"
        :: File.(
             Var.(!builddir)
             / match backend with Some b -> dir / b | None -> dir)
        :: flags
      else "-I" :: dir :: flags)
    include_dirs []

let catala_backend_flags
    ~autotest
    ~use_default_flags
    ~test_flags
    ~accepts_closure_conversion
    ~trace =
  lazy
    (List.map (fun w -> Expr.Word w)
    @@ (if autotest then ["--autotest"] else [])
    @
    if use_default_flags then if trace then [] else ["-O"]
    else
      List.filter
        (function
          | "-O" | "--optimize" -> true
          | "--closure-conversion" -> accepts_closure_conversion
          | _ -> false)
        test_flags)

let include_flags ~name:backend include_dirs =
  let open File in
  Expr.Word "-I"
  :: Word Var.(!tdir / backend)
  :: List.concat_map
       (fun d ->
         [
           Expr.Word "-I";
           Word
             ((if Filename.is_relative d then Var.(!builddir) / d else d)
             / backend);
         ])
       include_dirs

let default ~code_coverage ~(trace : bool) ~inplace ~config ~include_dirs =
  let options = config.Clerk_cli.file in
  let open Clerk_config in
  let options =
    if inplace then
      {
        options with
        global =
          {
            options.global with
            build_dir =
              File.make_relative_to ~dir:File.original_cwd
                Filename.current_dir_name;
          };
      }
    else options
  in
  let word s = Expr.Word s in
  let base_catala_flags =
    lazy
      ((if inplace then Expr.Word ("--stdlib=" ^ Lazy.force Poll.stdlib_dir)
        else Expr.Word ("--stdlib=" ^ File.(Var.(!builddir) / Scan.libcatala)))
       :: Expr.Word ("--directory=" ^ Var.(!builddir))
       :: List.map word options.global.catala_opts
      @ List.map word (Cli.lint_args options.global.lints))
  in
  (* [--trace] is needed to compile the modules with trace instrumentation. It
     is kept out of CATALA_FLAGS, in its own variable, so that [Clerk_rules] can
     still enable it at the end of the ninja file; and out of the flags
     forwarded to 'clerk runtest': every test would otherwise be interpreted
     with it, while only the files with #[trace.assert] attributes get it *)
  let catala_trace = lazy (if trace then [Expr.Word "--trace"] else []) in
  let includes = lazy (List.map word (includes include_dirs)) in
  let test_flags = config.Clerk_cli.test_flags in
  let def v x = Var.def ~overrides:options.variables v x in
  [
    def Var.ninja_required_version (lazy "1.7");
    (* use of implicit outputs *)
    def Var.builddir (lazy options.global.build_dir);
    def Var.runtime Poll.runtime_dir;
    def Var.clerk_exe Poll.clerk_exe;
    def Var.catala_exe
      (lazy
        (match options.global.catala_exe with
        | Some e -> File.check_exec e
        | None -> Lazy.force Poll.catala_exe));
    def Var.catala_flags base_catala_flags;
    def Var.catala_trace catala_trace;
    def Var.catala_includes includes;
    def Var.clerk_flags
      (lazy
        (word "-e"
         :: Var.(!!catala_exe)
         :: word ("--test-flags=" ^ String.concat "," test_flags)
         :: Lazy.force includes
        @ (if code_coverage then [word "--code-coverage"] else [])
        @ List.map
            (function
              | Expr.Word s -> word ("--catala-opts=" ^ s)
              | _ -> Message.error "Unallowed variable reference in Catala args")
            (Lazy.force base_catala_flags
            @ if code_coverage then [word "--whole-program"] else [])));
  ]
