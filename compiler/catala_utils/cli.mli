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

val languages : (string * backend_lang) list

val language_code : backend_lang -> string
(** Returns the lowercase two-letter language code *)

val file_lang : file -> backend_lang
(** Associates a file extension with its corresponding
    {!type: Global.backend_lang} string representation. *)

val extensions : (string * backend_lang) list
(** Returns the association list of the supported file extensions to their
    language. *)

(** {2 CLI flags and options} *)

val when_opt : when_enum Cmdliner.Arg.conv
val lint_opt : lint list Cmdliner.Arg.conv
val lint_name : lint -> string

val enum_list :
  ?sep:char ->
  ?docv:string ->
  (string * 'a list) list ->
  'a list Cmdliner.Arg.Conv.t
(** Cmdliner converter for a list of enumeration cases, with completion support.
    ['a] must support polymorphic equality *)

val all_lints : lint list
(** All lints, [All] included *)

val lint_args : (lint * bool) list -> string list
(** Turns lint settings back into catala arguments, e.g.
    [[UnusedVariable, true; IdenticalRules, false]] gives
    [["--enable-lint=unused-variable"; "--disable-lint=identical-rules"]] *)

module Flags : sig
  open Cmdliner

  module Global : sig
    val flags : options Term.t
    (** Global flags available to all commands. Note that parsing this term also
        performs some side-effects into [GlobalRefs] and sets up signal/error
        processing. Sets [input_src] to [Stdin "-stdin-"], use [options] for the
        full parser *)

    val options : options Term.t
    (** [flags] plus an additional positional argument for the input file *)

    val lints : (lint * bool) list Term.t
  end

  (** Parsers for all flags and options that commands can use *)

  val check_invariants : bool Term.t
  val quiet : bool Term.t
  val autotest : bool Term.t
  val no_typing : bool Term.t
  val wrap_weaved_output : bool Term.t
  val print_only_law : bool Term.t
  val ex_scope : string Term.t
  val ex_scope_opt : string option Term.t
  val ex_scopes : string list Term.t
  val ex_variable : string Term.t
  val output : raw_file option Term.t
  val optimize : bool Term.t
  val closure_conversion : bool Term.t
  val keep_special_ops : bool Term.t
  val monomorphize_types : bool Term.t
  val code_coverage : bool Term.t
  val dead_value_assignment : bool Term.t
  val no_struct_literals : bool Term.t
  val include_dirs : raw_file list Term.t
  val stdlib_dir : raw_file option Term.t
  val disable_counterexamples : bool Term.t
  val split_threshold : int option Term.t

  val extra_files : file list Term.t
  (** for the 'latex' command *)

  val lcalc : bool Term.t
  (** for the 'interpret' command *)

  val extension : string list Term.t
  (** for the 'depends' command *)

  val prefix : string option Term.t
  (** for the 'depends' command *)

  val subdir : string option Term.t
  (** for the 'depends' command *)

  val scope_input : Yojson.Safe.t option Term.t
  (** JSON used as scope input *)

  val output_format : format_enum Term.t
  (** Exported for clerk usage *)

  val trace : [ `FileName of raw_file | `Stdout ] option Term.t
  (** Exported for clerk usage *)

  val trace_format : format_enum option Term.t
  (** Exported for clerk usage *)
end

(** {2 Command-line application} *)

val version : string
val info : Cmdliner.Cmd.info

val s_plugins : string
(** Manpage section name for the installed plugins *)

val s_debug : string
(** Name of the manpage section for debugging commands (use as [~docs] arg to
    [Arg.info]) *)

val man_base : Cmdliner.Manpage.block list
(** Skeleton of the manpage shared by all commands *)

exception Exit_with of int
(** Exit with a specific exit code (but less brutally than [Sys.exit] which
    would bypass all finalisers) *)

(** {2 Other helpers} *)

val exec_dir : file
(** Returns the directory of the currently running executable *)

val autocomplete_mode : bool
(** [true] when the program was called from cmdliner special completion scripts,
    and should limit operations to the completion handled by cmdliner *)
