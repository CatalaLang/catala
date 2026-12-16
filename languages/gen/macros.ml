(* This file is part of the Catala compiler, a specification language
   for tax and social benefits computation rules. Copyright (C) 2026
   Inria, contributors: Vincent Botbol <vincent.botbol@inria.fr>

   Licensed under the Apache License, Version 2.0 (the "License"); you
   may not use this file except in compliance with the License. You
   may obtain a copy of the License at

   http://www.apache.org/licenses/LICENSE-2.0

   Unless required by applicable law or agreed to in writing, software
   distributed under the License is distributed on an "AS IS" BASIS,
   WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or
   implied. See the License for the specific language governing
   permissions and limitations under the License. *)

(** This file generates preprocessor directives that will populate the tokens of
    'compiler/surface/lexer.cppo.ml' *)

open Utils
open Locale

type re_kind = Str of string | Space | Unicode of Uchar.t

let string_to_regexp s =
  let s = utf8_seq s in
  let is_space = ( = ) 0x20 in
  let is_ascii = ( > ) 128 in
  let rec loop (acc, cl) s =
    let wrap_cl () =
      if cl = [] then acc
      else Str (String.of_seq (List.rev cl |> List.to_seq)) :: acc
    in
    match s () with
    | Seq.Nil -> List.rev (wrap_cl ())
    | Cons (c, r) ->
      let ic = Uchar.to_int c in
      if is_space ic then loop (Space :: wrap_cl (), []) r
      else if is_ascii ic then loop (acc, Uchar.to_char c :: cl) r
      else loop (Unicode c :: wrap_cl (), []) r
  in
  loop ([], []) s

let format_regexp ppf re =
  let open Format in
  let format_re_kind ppf = function
    | Str s ->
      if String.length s = 1 then fprintf ppf "'%s'" s
      else fprintf ppf "\"%s\"" s
    | Space -> fprintf ppf "space_plus"
    | Unicode c -> fprintf ppf "0x%x" (Uchar.to_int c)
  in
  (pp_print_list ~pp_sep:(fun ppf () -> fprintf ppf ", ") format_re_kind) ppf re

let expand_macros (language : language) : string -> string =
  (* Expanding all records for exhaustivity check *)
  let { name; code = _; keywords; specific_delimiters; builtins; directives } =
    language
  in
  (* keywords *)
  let {
    all;
    among;
    and_;
    and_then;
    assertion;
    but_replace;
    combine;
    condition;
    consequence;
    contains;
    content;
    context;
    data;
    day;
    declaration;
    decreasing;
    defined_as;
    definition;
    depends;
    else_;
    enum;
    exception_;
    exists;
    false_;
    filled;
    for_;
    if_;
    in_;
    increasing;
    initially;
    input;
    internal;
    is;
    label;
    let_;
    list;
    map_each;
    match_;
    maximum;
    minimum;
    month;
    not_;
    of_;
    option;
    or_;
    or_if_list_empty;
    order_increasing;
    order_decreasing;
    output;
    rule;
    scope;
    sort;
    state;
    struct_;
    such;
    sum;
    that;
    then_;
    to_;
    true_;
    type_;
    under_condition;
    we_have;
    wildcard;
    with_;
    with_v;
    xor;
    year;
  } =
    keywords
  in
  (* builtins *)
  let { types; optionals; functions } = builtins in
  let { boolean; date; decimal; duration; integer; money; position } = types in
  let { present; absent } = optionals in
  let { round; impossible; cardinal } = functions in
  (* specific_delimiters *)
  let { decimal_separator; money_unit; money_unit_position; money_delim } =
    specific_delimiters
  in
  (* directives *)
  let { external_; law_include; module_alias; module_def; module_use } =
    directives
  in
  let kw = Format.sprintf "%S" in
  let re s = Format.asprintf "%a" format_regexp (string_to_regexp s) in
  function
  | "LEXER_MODULE_NAME" -> String.capitalize_ascii name
  (* Keywords *)
  | "MS_AMONG" -> kw among
  | "MR_AMONG" -> re among
  | "MS_AND" -> kw and_
  | "MR_AND" -> re and_
  | "MS_AND_THEN" -> kw and_then
  | "MR_AND_THEN" -> re and_then
  | "MS_ASSERTION" -> kw assertion
  | "MR_ASSERTION" -> re assertion
  | "MS_BUT_REPLACE" -> kw but_replace
  | "MR_BUT_REPLACE" -> re but_replace
  | "MS_COMBINE" -> kw combine
  | "MR_COMBINE" -> re combine
  | "MS_CONDITION" -> kw condition
  | "MR_CONDITION" -> re condition
  | "MS_CONSEQUENCE" -> kw consequence
  | "MR_CONSEQUENCE" -> re consequence
  | "MS_CONTAINS" -> kw contains
  | "MR_CONTAINS" -> re contains
  | "MS_CONTENT" -> kw content
  | "MR_CONTENT" -> re content
  | "MS_CONTEXT" -> kw context
  | "MR_CONTEXT" -> re context
  | "MS_DATA" -> kw data
  | "MR_DATA" -> re data
  | "MS_DAY" -> kw day
  | "MR_DAY" -> re day
  | "MS_DECLARATION" -> kw declaration
  | "MR_DECLARATION" -> re declaration
  | "MS_DECREASING" -> kw decreasing
  | "MR_DECREASING" -> re decreasing
  | "MS_DEFINED_AS" -> kw defined_as
  | "MR_DEFINED_AS" -> re defined_as
  | "MS_DEFINITION" -> kw definition
  | "MR_DEFINITION" -> re definition
  | "MS_DEPENDS" -> kw depends
  | "MR_DEPENDS" -> re depends
  | "MS_ELSE" -> kw else_
  | "MR_ELSE" -> re else_
  | "MS_ENUM" -> kw enum
  | "MR_ENUM" -> re enum
  | "MS_EXCEPTION" -> kw exception_
  | "MR_EXCEPTION" -> re exception_
  | "MS_EXISTS" -> kw exists
  | "MR_EXISTS" -> re exists
  | "MS_FALSE" -> kw false_
  | "MR_FALSE" -> re false_
  | "MS_FILLED" -> kw filled
  | "MR_FILLED" -> re filled
  | "MS_FOR" -> kw for_
  | "MR_FOR" -> re for_
  | "MS_IF" -> kw if_
  | "MR_IF" -> re if_
  | "MS_IN" -> kw in_
  | "MR_IN" -> re in_
  | "MS_INCREASING" -> kw increasing
  | "MR_INCREASING" -> re increasing
  | "MS_INITIALLY" -> kw initially
  | "MR_INITIALLY" -> re initially
  | "MS_INPUT" -> kw input
  | "MR_INPUT" -> re input
  | "MS_INTERNAL" -> kw internal
  | "MR_INTERNAL" -> re internal
  | "MS_IS" -> kw is
  | "MR_IS" -> re is
  | "MS_LABEL" -> kw label
  | "MR_LABEL" -> re label
  | "MS_LET" -> kw let_
  | "MR_LET" -> re let_
  | "MS_LIST" -> kw list
  | "MR_LIST" -> re list
  | "MS_MAP_EACH" -> kw map_each
  | "MR_MAP_EACH" -> re map_each
  | "MS_MATCH" -> kw match_
  | "MR_MATCH" -> re match_
  | "MS_MAXIMUM" -> kw maximum
  | "MR_MAXIMUM" -> re maximum
  | "MS_MINIMUM" -> kw minimum
  | "MR_MINIMUM" -> re minimum
  | "MS_MONTH" -> kw month
  | "MR_MONTH" -> re month
  | "MS_NOT" -> kw not_
  | "MR_NOT" -> re not_
  | "MS_OF" -> kw of_
  | "MR_OF" -> re of_
  | "MS_OPTION" -> kw option
  | "MR_OPTION" -> re option
  | "MS_OR" -> kw or_
  | "MR_OR" -> re or_
  | "MS_OR_IF_LIST_EMPTY" -> kw or_if_list_empty
  | "MR_OR_IF_LIST_EMPTY" -> re or_if_list_empty
  | "MS_ORDER_INCREASING" -> kw order_increasing
  | "MR_ORDER_INCREASING" -> re order_increasing
  | "MS_ORDER_DECREASING" -> kw order_decreasing
  | "MR_ORDER_DECREASING" -> re order_decreasing
  | "MS_OUTPUT" -> kw output
  | "MR_OUTPUT" -> re output
  | "MS_RULE" -> kw rule
  | "MR_RULE" -> re rule
  | "MS_SCOPE" -> kw scope
  | "MR_SCOPE" -> re scope
  | "MS_SORT" -> kw sort
  | "MR_SORT" -> re sort
  | "MS_STATE" -> kw state
  | "MR_STATE" -> re state
  | "MS_STRUCT" -> kw struct_
  | "MR_STRUCT" -> re struct_
  | "MS_SUCH" -> kw such
  | "MR_SUCH" -> re such
  | "MS_SUM" -> kw sum
  | "MR_SUM" -> re sum
  | "MS_THAT" -> kw that
  | "MR_THAT" -> re that
  | "MS_THEN" -> kw then_
  | "MR_THEN" -> re then_
  | "MS_TO" -> kw to_
  | "MR_TO" -> re to_
  | "MS_TRUE" -> kw true_
  | "MR_TRUE" -> re true_
  | "MS_TYPE" -> kw type_
  | "MR_TYPE" -> re type_
  | "MS_UNDER_CONDITION" -> kw under_condition
  | "MR_UNDER_CONDITION" -> re under_condition
  | "MS_WE_HAVE" -> kw we_have
  | "MR_WE_HAVE" -> re we_have
  | "MS_WILDCARD" -> kw wildcard
  | "MR_WILDCARD" -> re wildcard
  | "MS_WITH" -> kw with_
  | "MR_WITH" -> re with_
  | "MS_WITH_V" -> kw with_v
  | "MR_WITH_V" -> re with_v
  | "MS_XOR" -> kw xor
  | "MR_XOR" -> re xor
  | "MS_YEAR" -> kw year
  | "MR_YEAR" -> re year
  | "MS_ALL" -> kw all
  | "MR_ALL" -> re all
  (* Specific delimiters *)
  | "MC_DECIMAL_SEPARATOR" -> Format.sprintf "'%c'" decimal_separator.[0]
  | "MR_MONEY_DELIM" -> Format.sprintf "'%c'" money_delim.[0]
  | "MS_MONEY_OP_SUFFIX" -> kw money_unit
  | "MR_MONEY_OP_SUFFIX" -> re money_unit
  | "MR_MONEY_PREFIX" ->
    if money_unit_position = `Right then "\"\""
    else
      Format.asprintf "%a, Star hspace" format_regexp
        (string_to_regexp money_unit)
  | "MR_MONEY_SUFFIX" ->
    if money_unit_position = `Left then "\"\""
    else
      Format.asprintf "Star hspace, %a" format_regexp
        (string_to_regexp money_unit)
  (* Builtins *)
  | "MS_BOOLEAN" -> kw boolean
  | "MR_BOOLEAN" -> re boolean
  | "MS_DATE" -> kw date
  | "MR_DATE" -> re date
  | "MS_DECIMAL" -> kw decimal
  | "MR_DECIMAL" -> re decimal
  | "MS_DURATION" -> kw duration
  | "MR_DURATION" -> re duration
  | "MS_INTEGER" -> kw integer
  | "MR_INTEGER" -> re integer
  | "MS_MONEY" -> kw money
  | "MR_MONEY" -> re money
  | "MS_POSITION" -> kw position
  | "MR_POSITION" -> re position
  | "MS_PRESENT" -> kw present
  | "MR_PRESENT" -> re present
  | "MS_ABSENT" -> kw absent
  | "MR_ABSENT" -> re absent
  | "MS_ROUND" -> kw round
  | "MR_ROUND" -> re round
  | "MS_IMPOSSIBLE" -> kw impossible
  | "MR_IMPOSSIBLE" -> re impossible
  | "MS_CARDINAL" -> kw cardinal
  | "MR_CARDINAL" -> re cardinal
  (* Directives *)
  | "MR_EXTERNAL" ->
    Format.asprintf "%a" format_regexp (string_to_regexp external_)
  | "MR_LAW_INCLUDE" ->
    Format.asprintf "%a" format_regexp (string_to_regexp law_include)
  | "MR_MODULE_ALIAS" ->
    Format.asprintf "%a" format_regexp (string_to_regexp module_alias)
  | "MR_MODULE_DEF" ->
    Format.asprintf "%a" format_regexp (string_to_regexp module_def)
  | "MR_MODULE_USE" ->
    Format.asprintf "%a" format_regexp (string_to_regexp module_use)
  | word -> word

let expand_string language =
  let re = Re.(compile (word (rep1 (alt [upper; char '_'])))) in
  let expand = expand_macros language in
  Re.replace re ~f:(fun g -> expand (Re.Group.get g 0)) ~all:true

let () =
  let code = Sys.argv.(1) in
  let lang =
    List.find (fun (_, l) -> l.code = code) (Languages.languages ()) |> snd
  in
  let expand = expand_string lang in
  try
    while true do
      print_endline (expand (read_line ()))
    done
  with End_of_file -> ()
