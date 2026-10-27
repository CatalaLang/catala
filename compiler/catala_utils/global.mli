(* This file is part of the Catala compiler, a specification language for tax
   and social benefits computation rules. Copyright (C) 2024 Inria,
   contributors: Louis Gesbert <louis.gesbert@inria.fr>

   Licensed under the Apache License, Version 2.0 (the "License"); you may not
   use this file except in compliance with the License. You may obtain a copy of
   the License at

   http://www.apache.org/licenses/LICENSE-2.0

   Unless required by applicable law or agreed to in writing, software
   distributed under the License is distributed on an "AS IS" BASIS, WITHOUT
   WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied. See the
   License for the specific language governing permissions and limitations under
   the License. *)

(** This module contains definitions of global flags and types used throughout.
    They should be defined from the command-line and never modified afterwards.
*)

type file = string
(** File names ; equal to [File.t] but let's avoid cyclic dependencies *)

type raw_file = private file
(** A file name that has not yet been resolved, [options.path_rewrite] must be
    called on it *)

type backend_lang = Languages.code

(** Lints performed on desugared programs; [All] stands for all of them *)
type lint =
  | EmptyDefinition
  | IdenticalRules
  | StateIgnoresPrevious
  | UnusedEnumConstructor
  | UnusedLocalVariable
  | UnusedStructField
  | UnusedVariable

(** The usual auto/always/never option argument *)
type when_enum = Auto | Always | Never

(** Format of error and warning messages output by the compiler. *)
type message_format_enum = Human | GNU | Lsp

(** Format of trace logs and interpretation results *)
type format_enum = Human | JSON

(** Sources for program input *)
type 'file input_src =
  | FileName of 'file  (** A file path to read from disk *)
  | Contents of string * 'file
      (** A raw string containing the code, and the corresponding (fake)
          filename *)
  | Stdin of 'file
      (** Read from stdin; the specified filename will be used for file lookups,
          error reportings, etc. *)

(** {2 Configuration globals} *)

type options = private {
  mutable input_src : file input_src;
  mutable language : backend_lang option;
  mutable debug : bool;
  mutable color : when_enum;
  mutable message_format : message_format_enum;
  mutable trace : Format.formatter Lazy.t option;
  mutable trace_format : format_enum;
  mutable output_format : format_enum;
  mutable plugins_dirs : file list;
  mutable disable_warnings : bool;
  mutable lints : (lint * bool) list;
  mutable max_prec_digits : int;
  mutable path_rewrite : raw_file -> file;
  mutable stop_on_error : bool;
  mutable no_fail_on_assert : bool;
  mutable check_trace_assertion : bool;
  mutable whole_program : bool;
  mutable bin_dir : string;
  mutable gen_external : bool;
  mutable dynlink : file list;
  mutable no_stdlib : bool;
}
(** Global options, common to all subcommands (note: the fields are internally
    mutable only for purposes of the [globals] toplevel value defined below) *)

val options : options
(** A global definition to the global options is provided for convenience, e.g.
    choosing the proper output in formatting functions. Prefer the use of the
    options returned by the command-line parsing whenever possible. *)

val trace_enabled : unit -> bool
(** Whether trace events should be generated and collected: true when either
    [options.trace] is set or [options.check_trace_assertion] is enabled. *)

val enforce_options :
  ?input_src:file input_src ->
  ?language:backend_lang option ->
  ?debug:bool ->
  ?color:when_enum ->
  ?message_format:message_format_enum ->
  ?trace:Format.formatter Lazy.t option ->
  ?trace_format:format_enum ->
  ?output_format:format_enum ->
  ?plugins_dirs:file list ->
  ?disable_warnings:bool ->
  ?lints:(lint * bool) list ->
  ?max_prec_digits:int ->
  ?path_rewrite:(raw_file -> file) ->
  ?stop_on_error:bool ->
  ?no_fail_on_assert:bool ->
  ?check_trace_assertion:bool ->
  ?whole_program:bool ->
  ?bin_dir:string ->
  ?gen_external:bool ->
  ?dynlink:file list ->
  ?no_stdlib:bool ->
  unit ->
  options
(** Sets up the global options (side-effect); for specific use-cases only, this
    should never be called from the compiler outside of the [Cli] module. Other
    proper uses include setting up the compiler library when using it directly
    through a specific front-end. *)

val input_src_file : file input_src -> file

val raw_file : string -> raw_file
(** Create a [raw_file], for use directly after parsing from the cmdline *)

val has_localised_stdlib : backend_lang -> bool
(** Returns true for languages which should use a specialised stdlib ; when
    false, the English stdlib must be used as fallback. *)

val lint_setting : (lint * bool) list -> lint -> bool option
(** [lint_setting settings l] is the last setting for [l], or [None] if neither
    is set *)
