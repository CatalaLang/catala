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

let md_target (module D : Markdown_backend.DIALECT) : (module Target.BACKEND) =
  (module Markdown_backend.Make (D))

(** List of builtins targets [name, [alias...], module]. *)
let builtins : (string * string list * (module Target.BACKEND)) list =
  [
    "gitlab-wiki", [], md_target (module Gitlab_wiki);
    "mkdocs", [], md_target (module Mkdocs);
    "zensical", [], md_target (module Zensical);
    "mdbook", ["md-books"], md_target (module Mdbook);
    "markdown", ["md"], md_target (module Markdown);
    "gfm", ["github"], md_target (module Gfm);
    "pure-markdown", ["pure-md"], md_target (module Pure_markdown);
    "html", [], (module Html : Target.BACKEND);
  ]

let available = List.map (fun (name, _, _) -> name) builtins

let select name =
  match
    List.find_opt
      (fun (canonical, aliases, _) -> name = canonical || List.mem name aliases)
      builtins
  with
  | Some (_, _, backend) -> backend
  | None ->
    Message.error "Unknown target: %s (expected: %s)" name
      (String.concat ", " available)
