(* This file is part of the Catala build system, a specification language for
   tax and social benefits computation rules. Copyright (C) 2024 Inria,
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

open Catala_utils

type backend = ..

val register_backend : name:string -> backend -> unit
val registered_backends : unit -> (string * backend) list
val backend_name : backend -> string

type doc_backend = Html | Latex

type global = {
  project_name : string option;
  include_dirs : File.t list;
  exclude_dirs : File.t list;
  build_dir : File.t;
  target_dir : File.t;
  catala_exe : File.t option;
  catala_opts : string list;
  lints : (Global.lint * bool) list;
  default_targets : string list;
  include_sources : bool;
  check_trace_assertion : bool option;
      (** Compare the values of the [#[trace.assert]] attributes against the
          interpreter's trace. Project-wide, since it drives the trace
          instrumentation of every compilation rule. [None] means the key is
          absent from the configuration, which is reported when a file does
          declare such attributes; an explicit [Some false] stays silent. *)
}

type target = {
  tname : string;
  tmodules : string list;
  ttests : File.t list;
  backends : backend list;
  dependencies : string list;
}

type doc = {
  name : string;
  kind : doc_backend;
  entrypoints : string list;
  doc_options : string list;
}

type custom_rule = {
  backend : backend;
  in_exts : string list; (* ocaml/%.cmi *)
  out_exts : string list; (* ocaml/%.cma *)
  commandline : string list;
      (* ${OCAMLOPT_EXE} ${OCAML_FLAGS} -I ${dir} ${in} -a -o ${out} *)
}

type backend_conf = { use_libs : string list }

type backends_conf = {
  ocaml : backend_conf;
  c : backend_conf;
  python : backend_conf;
  java : backend_conf;
}

type config_file = {
  global : global;
  variables : (string * string list) list;
  targets : target list;
  docs : doc list;
  custom_rules : custom_rule list;
  backends_conf : backends_conf;
}

type t = config_file

val default_config : t
val read : File.t -> t
val write : File.t -> t -> unit
