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

(** Registry of built-in documentation output targets. *)

val available : string list
(** Canonical names of all registered targets. *)

val select : string -> (module Target.BACKEND)
(** Resolves a target name (or alias such as ["md"], ["pure-md"], ["md-books"])
    to its {!Target.BACKEND} implementation. Raises a compiler error on unknown
    names. *)
