(* This file is part of the Catala compiler, a specification language for tax
   and social benefits computation rules. Copyright (C) 2020 Inria,
   contributors: Denis Merigoux <denis.merigoux@inria.fr>, Emile Rolley
   <emile.rolley@tuta.io>

   Licensed under the Apache License, Version 2.0 (the "License"); you may not
   use this file except in compliance with the License. You may obtain a copy of
   the License at

   http://www.apache.org/licenses/LICENSE-2.0

   Unless required by applicable law or agreed to in writing, software
   distributed under the License is distributed on an "AS IS" BASIS, WITHOUT
   WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied. See the
   License for the specific language governing permissions and limitations under
   the License. *)

open Global
module G = Global

(* Manipulation of types used by flags & options *)

(** Associates a {!type: Global.backend_lang} with its string represtation. *)
let languages =
  List.map (fun (c, l) -> l.Locale.code, c) (Languages.languages ())

let language_code =
  let rl = List.map (fun (a, b) -> b, a) languages in
  fun l -> List.assoc l rl

let message_format_opt = ["human", (Human : message_format_enum); "gnu", GNU]
let trace_format_opt = ["human", (Human : format_enum); "json", JSON]
let output_format_opt = ["human", (Human : format_enum); "json", JSON]

let lint_name = function
  | EmptyDefinition -> "empty-definition"
  | IdenticalRules -> "identical-rules"
  | StateIgnoresPrevious -> "state-ignores-previous"
  | UnusedEnumConstructor -> "unused-enum-constructor"
  | UnusedLocalVariable -> "unused-local-variable"
  | UnusedStructField -> "unused-struct-field"
  | UnusedVariable -> "unused-variable"

let all_lints =
  [
    EmptyDefinition;
    IdenticalRules;
    StateIgnoresPrevious;
    UnusedEnumConstructor;
    UnusedLocalVariable;
    UnusedStructField;
    UnusedVariable;
  ]

let lint_args lints =
  let enable, disable = List.partition snd lints in
  (if enable <> [] then
     [
       "--enable-lint="
       ^ String.concat "," (List.map (fun (l, _) -> lint_name l) enable);
     ]
   else [])
  @
  if disable <> [] then
    [
      "--disable-lint="
      ^ String.concat "," (List.map (fun (l, _) -> lint_name l) disable);
    ]
  else []

open Cmdliner

(* Arg converters for our custom types *)

let when_opt = Arg.enum ["auto", Auto; "always", Always; "never", Never]

let raw_file =
  Arg.conv ~docv:"FILE"
    ( (fun f -> Result.map raw_file (Arg.conv_parser Arg.string f)),
      fun ppf f -> Format.pp_print_string ppf (f :> string) )

let enum_list =
 fun ?(sep = ',') ?docv cases ->
  let open Arg in
  let completion =
    Completion.make
    @@ fun _ctx ~token ->
    let pfx, token =
      match List.rev (String.split_on_char sep token) with
      | [] -> [], ""
      | token :: rest ->
        List.filter (fun s -> List.mem_assoc s cases) rest, token
    in
    let selected =
      List.concat_map
        (fun s -> Option.value ~default:[] (List.assoc_opt s cases))
        pfx
    in
    let names =
      List.filter_map
        (fun (s, xs) ->
          if
            List.for_all (fun x -> List.mem x selected) xs
            || List.exists (fun sel -> List.mem sel xs) selected
          then None
          else Some s)
        cases
    in
    let rcat words = String.concat (String.make 1 sep) (List.rev words) in
    if names = [] then Ok [Completion.string (rcat pfx)]
    else
      match List.filter (String.starts_with ~prefix:token) names with
      | [s]
        when List.exists
               (fun n ->
                 List.exists
                   (fun x -> not (List.mem x (List.assoc s cases)))
                   (List.assoc n cases))
               names ->
        Ok (List.map Completion.string [rcat (s :: pfx); rcat ("" :: s :: pfx)])
      | cs -> Ok (List.map (fun s -> Completion.string (rcat (s :: pfx))) cs)
  in
  let base_conv = list ~sep (enum ?docv cases) in
  Conv.make ()
    ~parser:(fun s -> Result.map List.flatten (Conv.parser base_conv s))
    ~pp:(fun ppf x -> Conv.pp base_conv ppf [x])
    ~docv:(Conv.docv base_conv) ~completion

let lint_opt =
  enum_list ~docv:"LINT"
    (("all", all_lints) :: List.map (fun l -> lint_name l, [l]) all_lints)

(* Some helpers for catala sources *)

let file_lang filename =
  Languages.file_lang filename
  |> function
  | Some lang -> fst lang
  | None -> (
    match Global.options.language with
    | Some code -> code
    | None ->
      Format.kasprintf failwith
        "Could not infer language variant from the extension of \
         @{<yellow>%s@}, and @{<bold>--language@} was not specified"
        filename)

let exec_dir =
  let cmd = Sys.argv.(0) in
  if String.contains cmd '/' || String.contains cmd '\\' then
    (* Do not use Sys.executable_name, which may resolve symlinks: we want the
       original path. (e.g. _build/install/default/bin/foo is a symlink) *)
    Filename.dirname cmd
  else (* searched in PATH *)
    Filename.dirname Sys.executable_name

(* See https://erratique.ch/software/cmdliner/doc/cli.html#completion_protocol *)
let autocomplete_mode =
  Array.length Sys.argv >= 2
  && Sys.argv.(1) = "--__complete"
  &&
  (Unix.putenv "CMDLINER_LEGACY_PREFIXES" "false";
   true)

(** CLI flags and options *)

let s_plugins = "INSTALLED PLUGINS"
let s_debug = "DEBUGGING COMMANDS"

module Flags = struct
  open Cmdliner
  open Arg

  module Global = struct
    let info = info ~docs:Manpage.s_common_options

    let input_src =
      let arg =
        required
        & pos 0 (some non_dir_file) None
        & Arg.info [] ~docv:"FILE" ~docs:Manpage.s_arguments
            ~doc:"Catala master file to be compiled ($(b,-) for stdin)."
      in
      let conv s =
        if s = "-" then Stdin (Global.raw_file "-stdin-")
        else FileName (Global.raw_file s)
      in
      Term.(const conv $ arg)

    let language =
      value
      & opt (some (enum languages)) None
      & info ["l"; "language"] ~docv:"LANG"
          ~doc:
            "Locale variant of the input language to use when it can not be \
             inferred from the file extension."

    let debug =
      value
      & flag
      & info ["debug"; "d"]
          ~env:(Cmd.Env.info "CATALA_DEBUG")
          ~doc:"Prints debug information."

    let color =
      let unstyled =
        value
        & flag
        & info ["unstyled"]
            ~doc:"Removes styling (colors, etc.) from terminal output."
            ~deprecated:"Use $(b,--color=)$(i,never) instead"
      in
      let color =
        value
        & opt ~vopt:Always when_opt Auto
        & info ["color"]
            ~env:(Cmd.Env.info "CATALA_COLOR")
            ~doc:
              "Allow output of colored and styled text. Use $(i,auto), to \
               enable when the standard output is to a terminal, $(i,never) to \
               disable."
      in
      Term.(
        const (fun color unstyled -> if unstyled then Never else color)
        $ color
        $ unstyled)

    let message_format =
      value
      & opt (enum message_format_opt) Human
      & info ["message-format"]
          ~doc:
            "Selects the format of error and warning messages emitted by the \
             compiler. If set to $(i,human), the messages will be nicely \
             displayed and meant to be read by a human. If set to $(i, gnu), \
             the messages will be rendered according to the GNU coding \
             standards."

    let trace =
      let converter =
        conv ~docv:"FILE"
          ( (fun s ->
              if s = "-" then Ok `Stdout
              else if File.extension s |> String.starts_with ~prefix:"catala"
              then
                Error (`Msg "Output trace file cannot have a .catala extension")
              else
                let abs_f =
                  if Filename.is_relative s then
                    File.(original_cwd / s |> clean_path)
                  else s
                in
                Ok (`FileName (Global.raw_file abs_f))),
            fun ppf -> function
              | `Stdout -> Format.pp_print_string ppf "-"
              | `FileName f -> Format.pp_print_string ppf (f :> string) )
      in
      value
      & opt (some converter) None ~vopt:(Some `Stdout)
      & info ["trace"; "t"] ~docv:"FILE"
          ~env:(Cmd.Env.info "CATALA_TRACE")
          ~doc:
            "Displays a trace of the interpreter's computation or generates \
             trace instructions in translated programs. If set as a flag, the \
             trace is collected but only output to stdout if \
             $(b,--trace-format) is given. If $(docv) is defined, outputs the \
             trace to a file while interpreting, in JSON if $(docv) has a \
             $(i,.json) extension and in human-readable form otherwise.\n\
             Defining a filename does not affect code generation. Cannot use \
             .catala extension."

    let trace_format =
      value
      & opt (some (enum trace_format_opt)) None
      & info ["trace-format"]
          ~doc:
            "Selects the format of trace logs emitted by the interpreter. If \
             set to $(i,human), the messages will be nicely displayed and \
             meant to be read by a human. If set to $(i, json), the messages \
             will be emitted as a JSON structured object."

    let output_format =
      value
      & opt (enum output_format_opt) Human
      & info ["output-format"; "F"]
          ~doc:
            "Selects the format of interpretation results. If set to \
             $(i,human), the messages will be nicely displayed and meant to be \
             read by a human. If set to $(i, json), the messages will be \
             emitted as a JSON structured object."

    let plugins_dirs =
      let doc =
        "Set the given directory to be searched for backend plugins. Set to \
         $(b,-) to disable plugins"
      in
      let env = Cmd.Env.info "CATALA_PLUGINS" in
      let default =
        let ( / ) = Filename.concat in
        let dev_plugin_dir = exec_dir / "plugins" in
        if Sys.file_exists dev_plugin_dir then
          (* When running tests in place, may need to lookup in _build/default
             besides the exec *)
          [dev_plugin_dir]
        else
          (* Otherwise, assume a standard layout: "<prefix>/bin/catala" besides
             "<prefix>/lib/catala" *)
          [
            Filename.(dirname exec_dir) / "libexec" / "catala";
            Filename.(dirname exec_dir) / "lib" / "catala" / "plugins";
          ]
      in
      (value
      & opt_all string default
      & info ["plugin-dir"] ~docv:"DIR" ~env ~doc)
      |> fun dirs -> Term.(const (function ["-"] -> [] | dirs -> dirs) $ dirs)

    let disable_warnings =
      value
      & flag
      & info ["disable-warnings"]
          ~doc:"Disable all the warnings emitted by the compiler."

    let lints =
      let names flag ~doc = value & opt_all lint_opt [] & info [flag] ~doc in
      (* Disabling comes last, so that it takes precedence *)
      let make enable disable =
        List.concat_map (List.map (fun l -> l, true)) enable
        @ List.concat_map (List.map (fun l -> l, false)) disable
      in
      let alts = Arg.doc_alts (List.map lint_name all_lints) in
      Term.(
        const make
        $ names "enable-lint"
            ~doc:
              (Format.sprintf "Enable the given lints. $(docv) must be %s." alts)
        $ names "disable-lint"
            ~doc:
              (Format.sprintf
                 "Disable the given lints. $(docv) must be %s. Takes \
                  precedence over $(b,--enable-lint), and named lints take \
                  precedence over $(b,all)."
                 alts))

    let max_prec_digits =
      value
      & opt int 20
      & info
          ["p"; "max-digits-printed"]
          ~docv:"NUM"
          ~doc:
            "Maximum number of significant digits printed for decimal results."

    let name_flag =
      value
      & opt (some string) None
      & info ["name"] ~docv:"FILE"
          ~doc:
            "Treat the input as coming from a file with the given name. Useful \
             e.g. when reading from stdin"

    let directory =
      value
      & opt (some dir) None
      & info ["C"; "directory"] ~docv:"DIR"
          ~doc:
            "Behave as if run from the given directory for file and error \
             reporting. Does not affect resolution of files in arguments."

    let stop_on_error =
      value
      & flag
      & info ["x"; "stop-on-error"]
          ~doc:"Stops the compilation as soon as an error is encountered."

    let no_fail_on_assert =
      value
      & flag
      & info ["no-fail-on-assert"]
          ~doc:
            "Instead of reporting an error on assertion failure, reports a \
             warning and carry on with the interpretation as usual."

    let check_trace_assertion =
      let open Arg in
      value
      & flag
      & info ["check-trace-assertion"]
          ~doc:
            "Check the values asserted by the $(i,#[trace.assert]) attributes \
             against the execution trace, and fail if they don't match. \
             Requires a trace file in JSON format (see $(b,--trace) and \
             $(b,--trace-format))."

    let whole_program =
      value
      & flag
      & info ["W"; "whole-program"]
          ~doc:
            "Compile the full chain of module dependencies without requiring a \
             separate module compilation."

    let bin_dir =
      value
      & opt (some raw_file) None
      & info ["bin"] ~docv:"DIR"
          ~doc:
            "Directory containing compiled artifacts. This is used to load \
             shared modules. Defaults to the value of $(b,--directory) if that \
             is set, or to $(b,_build) otherwise, consistently with the \
             defaults used by clerk to create these files."

    let gen_external =
      value
      & flag
      & info ["gen-external"]
          ~doc:
            "Run on a file defining an external module, this generates \
             template files in the target language, to be used as a basis for \
             writing the corresponding implementation."

    let dynlink =
      let env = Cmd.Env.info "CATALA_DYNLINK" in
      let arg =
        value
        & opt_all (list filepath) []
        & info ["dynlink"] ~env
            ~doc:
              "Dynamically load the given OCaml shared object files before \
               loading any compiled Catala modules"
      in
      Term.(const List.flatten $ arg)

    let flags =
      let make
          language
          debug
          color
          message_format
          trace
          trace_format
          output_format
          plugins_dirs
          disable_warnings
          lints
          max_prec_digits
          directory
          stop_on_error
          no_fail_on_assert
          check_trace_assertion
          whole_program
          bin_dir
          gen_external
          dynlink : options =
        if debug then Printexc.record_backtrace true;
        let path_rewrite =
          match directory with
          | None -> fun (f : Global.raw_file) -> (f :> file)
          | Some to_dir -> (
            fun (f : Global.raw_file) ->
              match (f :> file) with
              | "-" -> "-"
              | f -> File.reverse_path ~to_dir f)
        in
        let trace, trace_format =
          match trace, trace_format with
          | None, _ -> None, trace_format
          | Some `Stdout, None ->
            (* Without a format, the trace is collected (e.g. for
               [--check-trace-assertion]) but not output *)
            ( Some (lazy (Format.make_formatter (fun _ _ _ -> ()) ignore)),
              trace_format )
          | Some `Stdout, Some _ ->
            Some (lazy (Message.std_ppf ())), trace_format
          | Some (`FileName (f : Global.raw_file)), Some _ ->
            ( Some
                (lazy
                  (Message.formatter_of_out_channel (open_out (f :> file)) ())),
              trace_format )
          | Some (`FileName f), None ->
            let trace_format =
              if Filename.extension (f :> file) = ".json" then JSON else Human
            in
            ( Some
                (lazy
                  (Message.formatter_of_out_channel (open_out (f :> file)) ())),
              Some trace_format )
        in
        let bin_dir =
          match bin_dir with
          | Some d -> path_rewrite d
          | None -> (
            match directory with
            | Some _ -> Filename.current_dir_name
            | None -> "_build")
        in
        let trace_format = Option.value trace_format ~default:Human in
        (* This sets some global refs for convenience, but most importantly
           returns the options record. *)
        Global.enforce_options ~language ~debug ~color ~message_format ~trace
          ~trace_format ~output_format ~plugins_dirs ~disable_warnings ~lints
          ~max_prec_digits ~path_rewrite ~stop_on_error ~no_fail_on_assert
          ~check_trace_assertion ~whole_program ~bin_dir ~gen_external ~dynlink
          ()
      in
      Term.(
        const make
        $ language
        $ debug
        $ color
        $ message_format
        $ trace
        $ trace_format
        $ output_format
        $ plugins_dirs
        $ disable_warnings
        $ lints
        $ max_prec_digits
        $ directory
        $ stop_on_error
        $ no_fail_on_assert
        $ check_trace_assertion
        $ whole_program
        $ bin_dir
        $ gen_external
        $ dynlink)

    let options =
      let make input_src name directory options : options =
        (* Set some global refs for convenience *)
        let input_src =
          let rename f =
            match name with None -> f | Some n -> Global.raw_file n
          in
          match input_src with
          | FileName f -> FileName (options.path_rewrite f)
          | Contents (str, f) -> Contents (str, options.path_rewrite (rename f))
          | Stdin f -> Stdin (options.path_rewrite (rename f))
        in
        Option.iter Sys.chdir directory;
        Global.enforce_options ~input_src ()
      in
      Term.(const make $ input_src $ name_flag $ directory $ flags)
  end

  let stdlib_dir =
    let no_stdlib =
      Arg.(
        value
        & flag
        & info ["no-stdlib"]
            ~doc:
              "Disable loading of the standard library. Required for compiling \
               the standard library itself.")
    in
    let stdlib =
      Arg.(
        value
        & opt raw_file File.(G.raw_file ("_build" / "libcatala"))
        & info ["stdlib"] ~docv:"DIR"
            ~env:(Cmd.Env.info "CATALA_STDLIB")
            ~doc:
              "Specifies where the standard library will be found. This is \
               normally handled automatically by $(b,clerk).")
    in
    Term.(
      const (fun no_stdlib stdlib -> if no_stdlib then None else Some stdlib)
      $ no_stdlib
      $ stdlib)

  let include_dirs =
    let arg =
      Arg.(
        value
        & opt_all (list ~sep:':' raw_file) []
        & info ["I"; "include"] ~docv:"DIR"
            ~env:(Cmd.Env.info "CATALA_INCLUDE")
            ~doc:
              "Make modules from the given directory available from \
               everywhere. Several dirs can be specified by repeating the flag \
               or separating them with '$(b,:)'.")
    in
    Term.(const List.flatten $ arg)

  let check_invariants =
    value
    & flag
    & info ["check-invariants"] ~doc:"Check structural invariants on the AST."

  let quiet =
    value
    & flag
    & info ["quiet"] ~doc:"Only display a short summary of results."

  let autotest =
    value
    & flag
    & info ["autotest"]
        ~env:(Cmd.Env.info "CATALA_AUTOTEST")
        ~doc:
          "Insert automatic test assertions in the compiled program. This \
           affects scopes marked with the $(i,#[test]) attribute, running the \
           interpreter to pre-compute their values, then adding runtime \
           assertions that ensure that the actual output of the scopes match \
           their pre-computed values. This is meaningful for validating the \
           different backends, guaranteeing consistency of their results that \
           of the interpreter."

  let no_typing =
    value
    & flag
    & info ["no-typing"] ~doc:"Don't check the consistency of types"

  let wrap_weaved_output =
    value
    & flag
    & info ["wrap"; "w"]
        ~doc:"Wraps literate programming output with a minimal preamble."

  let print_only_law =
    value
    & flag
    & info ["print-only-law"]
        ~doc:
          "In literate programming output, skip all code and metadata sections \
           and print only the text of the law."

  let ex_scope =
    required
    & opt (some string) None
    & info ["s"; "scope"] ~docv:"SCOPE" ~doc:"Scope to be focused on."

  let ex_scope_opt =
    value
    & opt (some string) None
    & info ["s"; "scope"] ~docv:"SCOPE" ~doc:"Scope to be focused on."

  let ex_scopes =
    value
    & opt_all string []
    & info ["s"; "scope"] ~docv:"SCOPE" ~doc:"Scope to be focused on."

  let ex_variable =
    required
    & opt (some string) None
    & info ["v"; "variable"] ~docv:"VARIABLE" ~doc:"Variable to be focused on."

  let output =
    value
    & opt (some raw_file) None
    & info ["output"; "o"] ~docv:"OUTPUT"
        ~env:(Cmd.Env.info "CATALA_OUT")
        ~doc:
          "$(i, OUTPUT) is the file that will contain the output of the \
           compiler. Defaults to $(i,FILE).$(i,EXT) where $(i,EXT) depends on \
           the chosen backend. Use $(b,-o -) for stdout."

  let optimize =
    value
    & flag
    & info ["optimize"; "O"]
        ~env:(Cmd.Env.info "CATALA_OPTIMIZE")
        ~doc:"Run compiler optimizations."

  let keep_special_ops =
    value
    & flag
    & info ["keep-special-ops"]
        ~doc:
          "During closure conversion (between Lcalc and Scalc), do not convert \
           the functional arguments of higher-order operators."

  let monomorphize_types =
    value
    & flag
    & info ["monomorphize-types"]
        ~doc:
          "In LCalc, replaces the polymorphic option type by monomorphized \
           versions of the enumeration, and transform tuples into named \
           structs. "

  let code_coverage =
    value
    & flag
    & info ["code-coverage"]
        ~doc:
          "When used with $(b,interpret),  outputs a binary dump of the code \
           coverage information gathered during the run. Be careful to always \
           use it in conjunction with $(b,--whole-program)."

  let dead_value_assignment =
    value
    & flag
    & info ["dead-value-assignment"]
        ~doc:
          "During the Lcalc->Scalc translation, insert dummy variable \
           assignments before raising terminal exception to please gradual \
           typing tools that check exhaustivity of variable definitions in \
           every code branch."

  let no_struct_literals =
    value
    & flag
    & info ["no-struct-literals"]
        ~doc:
          "During the Lcalc->Scalc translation, insert temporary variable \
           assignments to hold the result of array and structure \
           initializations (matches the absence of struct literals of C89)."

  let closure_conversion =
    value
    & flag
    & info ["closure-conversion"]
        ~doc:"Performs closure conversion on the lambda calculus."

  let disable_counterexamples =
    value
    & flag
    & info
        ["disable-counterexamples"]
        ~doc:
          "Disables the search for counterexamples. Useful when you want a \
           deterministic output from the Catala compiler, since provers can \
           have some randomness in them."

  let extra_files =
    value
    & pos_right 0 file []
    & Arg.info [] ~docv:"FILES" ~docs:Manpage.s_arguments
        ~doc:"Additional input files."

  let lcalc =
    value
    & flag
    & info ["lcalc"]
        ~doc:
          "Compile all the way to lcalc before interpreting (the default is to \
           interpret at dcalc stage). For debugging purposes."

  let extension =
    value
    & opt_all string []
    & info ["extension"; "e"] ~docv:"EXT"
        ~doc:
          "Replace the original file extensions with $(i,.EXT). If repeated, \
           the file will be listed once which each supplied extension."

  let prefix =
    value
    & opt (some string) None
    & info ["prefix"] ~docv:"PATH"
        ~doc:"Prepend the given path to each of the files in the returned list."

  let subdir =
    value
    & opt (some string) None
    & info ["subdir"] ~docv:"PATH"
        ~doc:
          "Append the given subdir at the end of the path of each of the files \
           in the returned list. Usually matches the name of the backend used."

  let scope_input : Yojson.Safe.t option Term.t =
    let converter =
      conv ~docv:"FILE|JSON"
        ( (fun s ->
            try
              let json =
                if s = "-" then Yojson.Safe.from_channel stdin
                else if Sys.file_exists s && not (Sys.is_directory s) then
                  let ic = open_in s in
                  Fun.protect
                    (fun () -> Yojson.Safe.from_channel ic)
                    ~finally:(fun () -> close_in ic)
                else Yojson.Safe.from_string s
              in
              Ok json
            with Yojson.Json_error _ ->
              Error (`Msg "argument is neither a file nor a valid JSON value.")),
          fun ppf -> Yojson.Safe.pretty_print ppf )
    in
    value
    & opt (some converter) None
    & info ["input"] ~docv:"FILE|JSON"
        ~doc:
          "Reads a JSON value from the given string or file ($(b,-) for stdin) \
           and uses it as input value when interpreting the given scope. See \
           also $(b,json-schema) command to generate the accepted JSON's \
           schema for a given scope."

  let split_threshold =
    let converter =
      conv
        ( (fun s ->
            Arg.conv_parser int s
            |> function
            | Ok i ->
              if i < 100 then Error (`Msg "value must be at least 100")
              else Ok i
            | e -> e),
          Format.pp_print_int )
    in
    value
    & opt (some converter) None
    & info ["split-threshold"] ~docv:"NUM"
        ~doc:
          "Maximum allowed size of a Catala expression before splitting into \
           multiple chunks. Only relevant for non-OCaml backends. Java is set \
           to 10,000 by default."

  let output_format = Global.output_format
  let trace = Global.trace
  let trace_format = Global.trace_format
end

(* Retrieve current version from dune *)
let version = Version.v

let man_header =
  [
    `S Manpage.s_description;
    `P
      "Catala is a domain-specific language for deriving \
       faithful-by-construction algorithms from legislative texts.";
  ]

let man_footer =
  [
    `S Manpage.s_common_options;
    `S Manpage.s_authors;
    `P "The authors are listed by alphabetical order:";
    `P "Vincent Botbol <$(i,vincent.botbol@inria.fr)>";
    `Noblank;
    `P "Nicolas Chataing <$(i,nicolas.chataing@ens.fr)>";
    `Noblank;
    `P "Alain Delaët-Tixeuil <$(i,alain.delaet--tixeuil@inria.fr)>";
    `Noblank;
    `P "Aymeric Fromherz <$(i,aymeric.fromherz@inria.fr)>";
    `Noblank;
    `P "Louis Gesbert <$(i,louis.gesbert@ocamlpro.com)>";
    `Noblank;
    `P "Denis Merigoux <$(i,denis.merigoux@inria.fr)>";
    `Noblank;
    `P "Emile Rolley <$(i,erolley@tutamail.com)>";
    `S Manpage.s_bugs;
    `P "Please file bug reports at https://github.com/CatalaLang/catala/issues";
  ]

let man_base = man_header @ man_footer

let info =
  let doc =
    "Compiler for Catala, a specification language for tax and social benefits \
     computation rules."
  in
  let man =
    man_header
    @ [
        `S Manpage.s_synopsis;
        `P "$(mname) [$(i,COMMAND)] $(i,FILE) [$(i,OPTION)]…";
        `P
          "Use $(mname) [$(i,COMMAND)] $(b,--hel)p for documentation on a \
           specific command";
        `S Manpage.s_commands;
        `S s_plugins;
        `S s_debug;
        `P
          "These commands are intended for debugging of the Catala compiler \
           itself, and unlikely to be useful to the end-user";
        `S Manpage.s_examples;
        `Pre "catala Interpret -s Foo file.catala_en";
        `Pre "catala Ocaml -o target/file.ml file.catala_en";
      ]
    @ man_footer
  in
  let exits = Cmd.Exit.defaults @ [Cmd.Exit.info ~doc:"on error." 1] in
  Cmd.info "catala" ~version ~doc ~exits ~man

exception Exit_with of int
