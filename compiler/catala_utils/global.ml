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

type file = string
type raw_file = file
type backend_lang = Languages.code

type lint =
  | EmptyDefinition
  | IdenticalRules
  | StateIgnoresPrevious
  | UnusedEnumConstructor
  | UnusedLocalVariable
  | UnusedStructField
  | UnusedVariable

type when_enum = Auto | Always | Never
type message_format_enum = Human | GNU | Lsp
type format_enum = Human | JSON

type 'file input_src =
  | FileName of 'file
  | Contents of string * 'file
  | Stdin of 'file
(* ['file] is expected to be [file] or [raw_file] *)

type options = {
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

(* Note: we force that the global options (ie options common to all commands)
   and the options available through global refs are the same. While this is a
   bit arbitrary, it makes some sense code-wise and provides some safeguard
   against explosion of the number of global references. Reducing the number of
   globals further would be nice though. *)
let options =
  {
    input_src = Stdin "-stdin-";
    language = None;
    debug = false;
    color = Auto;
    message_format = Human;
    trace = None;
    trace_format = Human;
    output_format = Human;
    plugins_dirs = [];
    disable_warnings = false;
    lints = [];
    max_prec_digits = 20;
    path_rewrite = (fun _ -> assert false);
    stop_on_error = false;
    no_fail_on_assert = false;
    check_trace_assertion = false;
    whole_program = false;
    bin_dir = Filename.current_dir_name;
    gen_external = false;
    dynlink = [];
    no_stdlib = false;
  }

let trace_enabled () = options.trace <> None || options.check_trace_assertion

let enforce_options
    ?input_src
    ?language
    ?debug
    ?color
    ?message_format
    ?trace
    ?trace_format
    ?output_format
    ?plugins_dirs
    ?disable_warnings
    ?lints
    ?max_prec_digits
    ?path_rewrite
    ?stop_on_error
    ?no_fail_on_assert
    ?check_trace_assertion
    ?whole_program
    ?bin_dir
    ?gen_external
    ?dynlink
    ?no_stdlib
    () =
  Option.iter (fun x -> options.input_src <- x) input_src;
  Option.iter (fun x -> options.language <- x) language;
  Option.iter (fun x -> options.debug <- x) debug;
  Option.iter (fun x -> options.color <- x) color;
  Option.iter (fun x -> options.message_format <- x) message_format;
  Option.iter (fun x -> options.trace <- x) trace;
  Option.iter (fun x -> options.trace_format <- x) trace_format;
  Option.iter (fun x -> options.output_format <- x) output_format;
  Option.iter (fun x -> options.plugins_dirs <- x) plugins_dirs;
  Option.iter (fun x -> options.disable_warnings <- x) disable_warnings;
  Option.iter (fun x -> options.lints <- x) lints;
  Option.iter (fun x -> options.max_prec_digits <- x) max_prec_digits;
  Option.iter (fun x -> options.path_rewrite <- x) path_rewrite;
  Option.iter (fun x -> options.stop_on_error <- x) stop_on_error;
  Option.iter (fun x -> options.no_fail_on_assert <- x) no_fail_on_assert;
  Option.iter
    (fun x -> options.check_trace_assertion <- x)
    check_trace_assertion;
  Option.iter (fun x -> options.whole_program <- x) whole_program;
  Option.iter (fun x -> options.bin_dir <- x) bin_dir;
  Option.iter (fun x -> options.gen_external <- x) gen_external;
  Option.iter (fun x -> options.dynlink <- x) dynlink;
  Option.iter (fun x -> options.no_stdlib <- x) no_stdlib;
  options

let input_src_file = function FileName f | Contents (_, f) | Stdin f -> f
let raw_file f = f
let has_localised_stdlib = function English.T | French.T -> true | _ -> false
let lint_setting settings l = List.assoc_opt l (List.rev settings)
