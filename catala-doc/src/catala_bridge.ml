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

type raw_item =
  | Raw_heading of { level : int; title : string; end_line : int option }
  | Raw_text of string
  | Raw_code_block of {
      is_metadata : bool;
      code : string;
      end_line : int option;
    }
  | Raw_include of { kind : Doc_ir.include_kind; end_line : int option }

type extracted = {
  lang : I18n.lang;
  module_name : string option;
  module_is_external : bool;
  is_test_only : bool;
  usages : (string * string option) list;
  items : raw_item list;
}

let drain_delayed_errors () =
  try Message.report_delayed_errors_if_any ()
  with Message.CompilerError _ | Message.CompilerErrors _ -> ()

let read_file_lines path =
  try File.contents path |> String.split_on_char '\n' |> Array.of_list
  with Sys_error _ -> [||]

let extract_raw_code_block ~source_lines ~fallback pos =
  let start_line = Pos.get_start_line pos in
  let end_line = Pos.get_end_line pos in
  let total = Array.length source_lines in
  if start_line < 1 || end_line < start_line || end_line > total then
    String.trim fallback
  else
    let is_blank i = String.trim source_lines.(i) = "" in
    let is_fence i =
      String.starts_with ~prefix:"```" (String.trim source_lines.(i))
    in
    let rec skip_forward i hi =
      if i <= hi && is_blank i then skip_forward (i + 1) hi else i
    in
    let rec skip_backward lo j =
      if j >= lo && is_blank j then skip_backward lo (j - 1) else j
    in
    let lo = skip_forward (start_line - 1) (end_line - 1) in
    let lo = if lo <= end_line - 1 && is_fence lo then lo + 1 else lo in
    let hi = skip_backward lo (end_line - 1) in
    let hi = if hi >= lo && is_fence hi then hi - 1 else hi in
    if lo > hi then ""
    else
      List.init (hi - lo + 1) (fun i -> Index.strip_cr source_lines.(lo + i))
      |> String.concat "\n"
      |> String.trim

let valid_end_line pos =
  let l = Pos.get_end_line pos in
  if l > 0 then Some l else None

let include_sentinel_prefix = "__CATALA_DOC_INC__:"

type ctx = {
  index : Index.t;
  on_broken_link : (Index.broken_link -> unit) option;
  src_file : string option;
  current_dir : string option;
  source_lines : string array;
}

let make_catala_include ctx ?line ?end_line sub_source =
  let target_slug =
    Index.resolve_target ?on_broken_link:ctx.on_broken_link
      ?src_file:ctx.src_file ?current_dir:ctx.current_dir ?line ctx.index
      sub_source
  in
  Raw_include
    {
      kind =
        Doc_ir.Catala_include { target_slug; label = File.basename sub_source };
      end_line;
    }

let split_law_text_with_includes ctx text =
  let prefix_len = String.length include_sentinel_prefix in
  let flush_text items = function
    | [] -> items
    | rev_lines ->
      let chunk = String.concat "\n" (List.rev rev_lines) in
      if chunk = "" then items else Raw_text chunk :: items
  in
  let items, text_acc =
    List.fold_left
      (fun (items, text_acc) line ->
        let trimmed = String.trim line in
        if String.starts_with ~prefix:include_sentinel_prefix trimmed then
          let sub_source =
            String.sub trimmed prefix_len (String.length trimmed - prefix_len)
          in
          make_catala_include ctx sub_source :: flush_text items text_acc, []
        else items, line :: text_acc)
      ([], [])
      (String.split_on_char '\n' text)
  in
  List.rev (flush_text items text_acc)

let rec collect_law_structure ctx (item : Ast.law_structure) : raw_item list =
  match item with
  | Ast.LawText text -> split_law_text_with_includes ctx text
  | Ast.LawHeading (heading, children) ->
    let title, pos = heading.law_heading_name in
    let level = heading.law_heading_precedence + 1 in
    Raw_heading { level; title; end_line = valid_end_line pos }
    :: List.concat_map (collect_law_structure ctx) children
  | Ast.CodeBlock { source = code_str, source_pos; is_metadata; _ } ->
    let code =
      extract_raw_code_block ~source_lines:ctx.source_lines ~fallback:code_str
        source_pos
    in
    [Raw_code_block { is_metadata; code; end_line = valid_end_line source_pos }]
  | Ast.LawInclude (Ast.CatalaFile (filename, pos)) ->
    [
      make_catala_include ctx ~line:(Pos.get_start_line pos)
        ?end_line:(valid_end_line pos) filename;
    ]
  | Ast.LawInclude (Ast.PdfFile ((file, pos), page)) ->
    let target_slug = Index.find_asset_opt ctx.index file in
    [
      Raw_include
        {
          kind =
            Doc_ir.Pdf_include
              { target_slug; filename = File.basename file; page };
          end_line = valid_end_line pos;
        };
    ]
  | Ast.LawInclude (Ast.LegislativeText (txt, pos)) ->
    let trimmed = String.trim txt in
    let is_url =
      String.starts_with ~prefix:"http://" trimmed
      || String.starts_with ~prefix:"https://" trimmed
    in
    [
      Raw_include
        {
          kind = Doc_ir.Legislative_ref { text = trimmed; is_url };
          end_line = valid_end_line pos;
        };
    ]
  | Ast.ModuleDef _ | Ast.ModuleUse _ -> []

let has_test_attr pos =
  List.exists
    (function
      | Shared_ast.Test -> true
      | Shared_ast.Src ((["test"], _), _, _) -> true
      | _ -> false)
    (Pos.attrs pos)

let compute_is_test_only (items : Ast.law_structure list) =
  let step_item (test_scopes, has_other, scope_uses) (item, pos) =
    match item with
    | Ast.ScopeDecl { scope_decl_name = name, name_pos; _ } ->
      if has_test_attr name_pos || has_test_attr pos then
        String.Set.add name test_scopes, has_other, scope_uses
      else test_scopes, true, scope_uses
    | Ast.ScopeUse { scope_use_name = name, name_pos; _ } ->
      if has_test_attr name_pos || has_test_attr pos then
        String.Set.add name test_scopes, has_other, scope_uses
      else test_scopes, has_other, name :: scope_uses
    | Ast.Topdef _ | Ast.StructDecl _ | Ast.EnumDecl _ | Ast.AbstractTypeDecl _
      ->
      test_scopes, true, scope_uses
  in
  let rec visit acc = function
    | Ast.LawHeading (_, children) -> List.fold_left visit acc children
    | Ast.CodeBlock { code = code_items; _ } ->
      List.fold_left step_item acc code_items
    | Ast.LawText _ | Ast.LawInclude _ | Ast.ModuleDef _ | Ast.ModuleUse _ ->
      acc
  in
  let test_scopes, has_other, scope_uses =
    List.fold_left visit (String.Set.empty, false, []) items
  in
  (not (String.Set.is_empty test_scopes))
  && (not has_other)
  && List.for_all (fun name -> String.Set.mem name test_scopes) scope_uses

let extract ~index ?on_broken_link ?src_file (file_path : string) : extracted =
  let resolve_included_file sub_source =
    Global.Contents (include_sentinel_prefix ^ sub_source ^ "\n", sub_source)
  in
  let program =
    Fun.protect ~finally:drain_delayed_errors (fun () ->
        let p =
          Parser_driver.parse_top_level_file ~resolve_included_file
            (Global.FileName file_path)
        in
        Message.report_delayed_errors_if_any ();
        p)
  in
  let current_dir =
    Option.map
      (fun f ->
        let d = File.dirname f in
        if d = "." then "" else d)
      src_file
  in
  let ctx =
    {
      index;
      on_broken_link;
      src_file;
      current_dir;
      source_lines = read_file_lines file_path;
    }
  in
  let module_name, module_is_external =
    match program.program_module with
    | Some (m : Ast.program_module) ->
      let name, _ = m.module_name in
      Some name, m.module_is_external
    | None -> None, false
  in
  let usages =
    program.program_used_modules
    |> List.map (fun (u : Ast.module_use) ->
        let name, _ = u.mod_use_name in
        let alias, _ = u.mod_use_alias in
        name, if alias = name then None else Some alias)
  in
  {
    lang = program.program_lang;
    module_name;
    module_is_external;
    is_test_only = compute_is_test_only program.program_items;
    usages;
    items = List.concat_map (collect_law_structure ctx) program.program_items;
  }
