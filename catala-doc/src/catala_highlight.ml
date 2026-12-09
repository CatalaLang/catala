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
open Surface

let escape_html = Target.escape_html

let add_span buf cls text =
  Buffer.add_string buf "<span class=\"";
  Buffer.add_string buf cls;
  Buffer.add_string buf "\">";
  Buffer.add_string buf (escape_html text);
  Buffer.add_string buf "</span>"

let find_char_before s ~from ~stop ch =
  match String.index_from_opt s from ch with
  | Some i when i < stop -> i
  | _ -> stop

let emit_gap buf code start stop =
  let rec loop i =
    if i >= stop then ()
    else if code.[i] = '#' then (
      let nl = find_char_before code ~from:(i + 1) ~stop '\n' in
      add_span buf "hl-cm" (String.sub code i (nl - i));
      loop nl)
    else
      let next = find_char_before code ~from:(i + 1) ~stop '#' in
      Buffer.add_string buf (escape_html (String.sub code i (next - i)));
      loop next
  in
  if stop > start then loop start

let find_string_start code cursor tok_end =
  let rec loop i =
    if i >= tok_end then cursor
    else if code.[i] = '#' then
      let nl = find_char_before code ~from:(i + 1) ~stop:tok_end '\n' in
      loop (nl + 1)
    else if code.[i] = '"' then i
    else loop (i + 1)
  in
  loop cursor

let classify_token (module L : Lexer_common.LocalisedLexer) = function
  | Tokens.DOCSTRING _ -> Some "hl-cm"
  | Tokens.STRING _ -> Some "hl-str"
  | Tokens.INT_LITERAL _ | Tokens.DECIMAL_LITERAL _ | Tokens.MONEY_AMOUNT _
  | Tokens.DATE_LITERAL _ | Tokens.TRUE | Tokens.FALSE | Tokens.PERCENT ->
    Some "hl-num"
  | Tokens.DATE | Tokens.CONDITION | Tokens.UIDENT _ -> Some "hl-ty"
  | Tokens.LIDENT s ->
    if Option.is_some (L.lex_primitive_type s) then Some "hl-ty"
    else if Option.is_some (L.lex_builtin s) then Some "hl-kw"
    else None
  | Tokens.SCOPE | Tokens.CONSEQUENCE | Tokens.DATA | Tokens.DEPENDS
  | Tokens.DECLARATION | Tokens.CONTEXT | Tokens.DECREASING | Tokens.INCREASING
  | Tokens.OF | Tokens.LIST | Tokens.OPTION | Tokens.CONTAINS | Tokens.ENUM
  | Tokens.SUM | Tokens.FILLED | Tokens.DEFINITION | Tokens.STATE | Tokens.LABEL
  | Tokens.EXCEPTION | Tokens.DEFINED_AS | Tokens.MATCH | Tokens.WILDCARD
  | Tokens.TYPE | Tokens.WITH | Tokens.UNDER_CONDITION | Tokens.IF | Tokens.THEN
  | Tokens.ELSE | Tokens.CONTENT | Tokens.STRUCT | Tokens.ASSERTION
  | Tokens.WITH_V | Tokens.FOR | Tokens.ALL | Tokens.WE_HAVE | Tokens.RULE
  | Tokens.LET | Tokens.EXISTS | Tokens.IN | Tokens.AMONG | Tokens.COMBINE
  | Tokens.MAP_EACH | Tokens.TO | Tokens.SUCH | Tokens.THAT | Tokens.SORT
  | Tokens.ORDER_ASCENDING | Tokens.ORDER_DESCENDING | Tokens.AND_THEN
  | Tokens.AND | Tokens.OR | Tokens.XOR | Tokens.NOT | Tokens.MAXIMUM
  | Tokens.MINIMUM | Tokens.IS | Tokens.OR_IF_LIST_EMPTY | Tokens.BUT_REPLACE
  | Tokens.INITIALLY | Tokens.YEAR | Tokens.MONTH | Tokens.DAY | Tokens.INPUT
  | Tokens.OUTPUT | Tokens.INTERNAL | Tokens.EXTERNAL ->
    Some "hl-kw"
  | Tokens.SEMICOLON | Tokens.RPAREN | Tokens.RBRACKET | Tokens.RBRACE
  | Tokens.PLUSPLUS | Tokens.PLUS _ | Tokens.NOT_EQUAL | Tokens.MULT _
  | Tokens.MODULE_USE | Tokens.MODULE_DEF | Tokens.MODULE_ALIAS | Tokens.MINUS _
  | Tokens.LPAREN | Tokens.LINESKIP | Tokens.LESSER_EQUAL _ | Tokens.LESSER _
  | Tokens.LBRACKET | Tokens.LBRACE | Tokens.LAW_TEXT _ | Tokens.LAW_INCLUDE
  | Tokens.LAW_HEADING _ | Tokens.GREATER_EQUAL _ | Tokens.GREATER _
  | Tokens.EQUAL | Tokens.EOF | Tokens.END_DIRECTIVE | Tokens.END_CODE _
  | Tokens.DOT | Tokens.DIV _ | Tokens.DIRECTIVE_ARG _ | Tokens.COMMA
  | Tokens.COLON | Tokens.BEGIN_METADATA | Tokens.BEGIN_DIRECTIVE
  | Tokens.BEGIN_CODE | Tokens.AT_PAGE _ | Tokens.ATTR_START | Tokens.ALT ->
    None

let drain_delayed_errors () =
  try Message.report_delayed_errors_if_any ()
  with Message.CompilerError _ | Message.CompilerErrors _ -> ()

let with_code_lexer f =
  Fun.protect ~finally:drain_delayed_errors (fun () ->
      Lexer_common.with_lexing_context "<highlight>" (fun () ->
          let saved_ctx = !Lexer_common.context in
          Fun.protect
            ~finally:(fun () -> Lexer_common.context := saved_ctx)
            (fun () ->
              Lexer_common.context := Lexer_common.Code;
              f ())))

let next_code_token (module L : Lexer_common.LocalisedLexer) lexbuf =
  try Some (L.lex_code lexbuf)
  with
  | Message.CompilerError _ | Message.CompilerErrors _
  | Lexer_common.Lexing_error _ | Sedlexing.MalFormed | Invalid_argument _
  | Failure _
  ->
    None

let highlight ~(lang : I18n.lang) (code : string) : string =
  let (module L) = I18n.lexer_of_lang lang in
  let orig_len = String.length code in
  (* Append a trailing newline so line comments on the last line satisfy
     [lex_code]'s [eol] rule *)
  let lexbuf = Sedlexing.Utf8.from_string (code ^ "\n") in
  let buf = Buffer.create (orig_len * 2) in
  let rec loop cursor attr_state =
    match next_code_token (module L) lexbuf with
    | None | Some Tokens.EOF | Some (Tokens.END_CODE _) -> (
      match attr_state with
      | Some (s, _) when orig_len > s ->
        add_span buf "hl-attr" (String.sub code s (orig_len - s))
      | None when orig_len > cursor -> emit_gap buf code cursor orig_len
      | _ -> ())
    | Some tok ->
      let p_start, p_end = Sedlexing.lexing_bytes_positions lexbuf in
      let tok_end = min orig_len p_end.Lexing.pos_cnum in
      let tok_start =
        match tok with
        | Tokens.STRING _ -> find_string_start code cursor tok_end
        | _ -> min orig_len p_start.Lexing.pos_cnum
      in
      let next_attr =
        match attr_state, tok with
        | None, Tokens.ATTR_START ->
          emit_gap buf code cursor tok_start;
          Some (tok_start, 1)
        | Some (s, depth), Tokens.LBRACKET -> Some (s, depth + 1)
        | Some (s, depth), Tokens.RBRACKET when depth <= 1 ->
          add_span buf "hl-attr" (String.sub code s (tok_end - s));
          None
        | Some (s, depth), Tokens.RBRACKET -> Some (s, depth - 1)
        | Some _, _ -> attr_state
        | None, _ ->
          emit_gap buf code cursor tok_start;
          (if tok_end > tok_start then
             let slice = String.sub code tok_start (tok_end - tok_start) in
             match classify_token (module L) tok with
             | Some cls -> add_span buf cls slice
             | None -> Buffer.add_string buf (escape_html slice));
          None
      in
      loop tok_end next_attr
  in
  with_code_lexer (fun () -> loop 0 None);
  Buffer.contents buf
