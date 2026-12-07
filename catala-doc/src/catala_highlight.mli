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

(** Offline HTML syntax highlighter for Catala code blocks, driven directly by
    Catala's own localized [sedlex] lexer ([Surface.Lexer_{en,fr,pl}.lex_code]).
*)

val highlight : lang:I18n.lang -> string -> string
(** [highlight ~lang code] lexes [code] with Catala's surface lexer for [lang]
    and returns HTML-escaped [code] wrapped with semantic [<span class="hl-*">]
    tokens:
    - [hl-kw]: Catala keywords and built-in functions
    - [hl-ty]: primitive types and capitalized type/constructor/module names
    - [hl-cm]: line comments ([# ...]) and docstrings ([## ...])
    - [hl-attr]: attributes ([#[...]])
    - [hl-str]: string literals
    - [hl-num]: numbers, money/percentage literals, dates, and booleans *)
