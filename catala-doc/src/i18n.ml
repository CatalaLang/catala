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

type lang = Global.backend_lang
type status_kind = [ `Valid | `In_progress | `Draft | `Obsolete | `To_test ]

let status_kind_to_string = function
  | `Valid -> "valid"
  | `In_progress -> "in-progress"
  | `Draft -> "draft"
  | `Obsolete -> "obsolete"
  | `To_test -> "to-test"

type t = {
  overrides : string String.Map.t;
  status_aliases : status_kind String.Map.t;
  status_colors : (status_kind * string) list;
}

let default =
  {
    overrides = String.Map.empty;
    status_aliases = String.Map.empty;
    status_colors = [];
  }

let casefold s = Ubase.from_utf8 ~strip:"" s |> String.lowercase_ascii

let truncate_utf8 ~max_chars s =
  let len = String.length s in
  if max_chars <= 0 || len = 0 then ""
  else
    let target = max 0 (max_chars - 3) in
    let rec scan i n prefix_end =
      if i >= len then s
      else if n >= max_chars then String.sub s 0 prefix_end ^ "..."
      else
        let prefix_end = if n = target then i else prefix_end in
        let step =
          max 1 (Uchar.utf_decode_length (String.get_utf_8_uchar s i))
        in
        scan (i + step) (n + 1) prefix_end
    in
    scan 0 0 0

let status_kind_of_string s =
  match casefold (String.trim s) with
  | "valid" | "validated" -> Some `Valid
  | "in-progress" | "in_progress" | "in progress" | "wip" -> Some `In_progress
  | "draft" -> Some `Draft
  | "obsolete" | "deprecated" -> Some `Obsolete
  | "to-test" | "to_test" | "to test" | "testing" -> Some `To_test
  | _ -> None

let create ~i18n ~status ~status_colors =
  let overrides =
    List.fold_left
      (fun acc (k, v) -> String.Map.add (casefold k) v acc)
      String.Map.empty i18n
  in
  let status_aliases =
    List.fold_left
      (fun acc (raw, kind_str) ->
        match status_kind_of_string kind_str with
        | Some kind -> String.Map.add (casefold raw) kind acc
        | None ->
          Message.error
            "Invalid status kind '%s' for status '%s' in docgen.toml \
             (expected: valid, in-progress, draft, obsolete, to-test)"
            kind_str raw)
      String.Map.empty status
  in
  let status_colors =
    List.filter_map
      (fun (kind_str, color) ->
        match status_kind_of_string kind_str with
        | Some kind ->
          let c = String.trim color in
          if c = "" then None else Some (kind, c)
        | None ->
          Message.error
            "Invalid status kind '%s' in [status_colors] of docgen.toml \
             (expected: valid, in-progress, draft, obsolete, to-test)"
            kind_str)
      status_colors
  in
  { overrides; status_aliases; status_colors }

let override cfg key default_val =
  match String.Map.find_opt key cfg.overrides with
  | Some v -> v
  | None -> default_val

let count_placeholder_re = Re.compile (Re.str "%d")

let override_count cfg key count default_val =
  match String.Map.find_opt key cfg.overrides with
  | Some tmpl ->
    Re.replace_string count_placeholder_re ~by:(string_of_int count) tmpl
  | None -> default_val

let of_string s =
  let key = casefold (String.trim s) in
  match List.assoc_opt key Cli.languages with
  | Some _ as l -> l
  | None -> (
    match key with
    | "english" -> Some `En
    | "french" | "francais" -> Some `Fr
    | "polish" | "polski" -> Some `Pl
    | _ -> None)

let to_string = Cli.language_code

let lexer_of_lang : lang -> (module Lexer_common.LocalisedLexer) = function
  | `En -> (module Lexer_en)
  | `Fr -> (module Lexer_fr)
  | `Pl -> (module Lexer_pl)

let detect_from_filename filename =
  List.assoc_opt (File.extension filename) Cli.extensions

let detect ?(default = `En) ~filename () =
  match detect_from_filename filename with Some l -> l | None -> default

let inclusion_label ?(cfg = default) lang =
  override cfg "inclusion"
    (match lang with
    | `Fr -> "Inclusion"
    | `En -> "Include"
    | `Pl -> "Dołączenie")

let pdf_document_label ?(cfg = default) lang =
  override cfg "pdf_document"
    (match lang with
    | `Fr -> "Document PDF"
    | `En -> "PDF document"
    | `Pl -> "Dokument PDF")

let pdf_page_label lang ~page =
  match lang with
  | `Fr | `En -> Printf.sprintf "(page %d)" page
  | `Pl -> Printf.sprintf "(strona %d)" page

let legislative_ref_label ?(cfg = default) lang =
  override cfg "legislative_ref"
    (match lang with
    | `Fr -> "Référence législative"
    | `En -> "Legislative reference"
    | `Pl -> "Odniesienie prawne")

let external_label ?(cfg = default) lang =
  override cfg "external"
    (match lang with
    | `Fr -> "externe"
    | `En -> "external"
    | `Pl -> "zewnętrzny")

let imports_summary ?(cfg = default) lang ~count =
  override_count cfg "imports" count
    (match lang with
    | `Fr -> Printf.sprintf "Imports / Dépendances (%d)" count
    | `En -> Printf.sprintf "Imports / Dependencies (%d)" count
    | `Pl -> Printf.sprintf "Importy / Zależności (%d)" count)

let alias_word = function `Fr | `En | `Pl -> "alias"

let catala_metadata_summary ?(cfg = default) lang =
  override cfg "catala_metadata"
    (match lang with
    | `Fr -> "Métadonnées Catala"
    | `En -> "Catala metadata"
    | `Pl -> "Metadane Catala")

let catala_code_summary ?(cfg = default) lang =
  override cfg "catala_code"
    (match lang with
    | `Fr -> "Code Catala"
    | `En -> "Catala code"
    | `Pl -> "Kod Catala")

let admonition_title ?(cfg = default) lang adm_type =
  let key = String.lowercase_ascii adm_type in
  override cfg ("admonition_" ^ key)
    (let table =
       match lang with
       | `Fr ->
         [
           "note", "Note";
           "abstract", "Résumé";
           "tip", "Astuce";
           "info", "Information";
           "success", "Réussite";
           "warning", "Attention";
           "danger", "Danger";
           "question", "Question";
           "example", "Exemple";
           "bug", "Bug";
           "quote", "Citation";
           "failure", "Échec";
         ]
       | `En ->
         [
           "note", "Note";
           "abstract", "Abstract";
           "tip", "Tip";
           "info", "Info";
           "success", "Success";
           "warning", "Warning";
           "danger", "Danger";
           "question", "Question";
           "example", "Example";
           "bug", "Bug";
           "quote", "Quote";
           "failure", "Failure";
         ]
       | `Pl ->
         [
           "note", "Notatka";
           "abstract", "Streszczenie";
           "tip", "Wskazówka";
           "info", "Informacja";
           "success", "Sukces";
           "warning", "Ostrzeżenie";
           "danger", "Niebezpieczeństwo";
           "question", "Pytanie";
           "example", "Przykład";
           "bug", "Błąd";
           "quote", "Cytat";
           "failure", "Niepowodzenie";
         ]
     in
     List.assoc_opt key table
     |> Option.value ~default:(String.capitalize_ascii key))

let status_label lang : status_kind -> string = function
  | `Valid -> (
    match lang with
    | `Fr -> "Validé"
    | `En -> "Validated"
    | `Pl -> "Zatwierdzone")
  | `In_progress -> (
    match lang with
    | `Fr -> "En cours"
    | `En -> "In progress"
    | `Pl -> "W trakcie")
  | `Draft -> (
    match lang with `Fr -> "Brouillon" | `En -> "Draft" | `Pl -> "Szkic")
  | `Obsolete -> (
    match lang with
    | `Fr -> "Obsolète"
    | `En -> "Obsolete"
    | `Pl -> "Przestarzałe")
  | `To_test -> (
    match lang with
    | `Fr -> "À tester"
    | `En -> "To test"
    | `Pl -> "Do przetestowania")

let status_badge ?(cfg = default) lang raw_status =
  let trimmed = String.trim raw_status in
  let folded = casefold trimmed in
  let key =
    override cfg "status_key"
      (match lang with `Fr -> "Statut" | `En -> "Status" | `Pl -> "Status")
  in
  match String.Map.find_opt folded cfg.status_aliases with
  | Some kind -> Some (key, trimmed, kind)
  | None ->
    let kind : status_kind option =
      match folded with
      | "valide" | "valid" | "validated" | "zatwierdzone" -> Some `Valid
      | "en cours" | "in progress" | "wip" | "w trakcie" -> Some `In_progress
      | "brouillon" | "draft" | "szkic" -> Some `Draft
      | "obsolete" | "deprecated" | "przestarzale" -> Some `Obsolete
      | "a tester" | "to test" | "testing" | "do przetestowania" ->
        Some `To_test
      | _ -> None
    in
    Option.map (fun kind -> key, status_label lang kind, kind) kind

let status_color ?(cfg = default) kind = List.assoc_opt kind cfg.status_colors

let glossary_col_term ?(cfg = default) lang =
  override cfg "glossary_term"
    (match lang with
    | `Fr -> "Terme / Acronyme"
    | `En -> "Term / Acronym"
    | `Pl -> "Termin / Akronim")

let glossary_col_definition ?(cfg = default) lang =
  override cfg "glossary_definition"
    (match lang with
    | `Fr -> "Définition"
    | `En -> "Definition"
    | `Pl -> "Definicja")

let html_doc_index_title ?(cfg = default) lang =
  override cfg "doc_index_title"
    (match lang with
    | `Fr -> "Index de la documentation"
    | `En -> "Documentation Index"
    | `Pl -> "Indeks dokumentacji")

let html_index_crumb ?(cfg = default) lang =
  override cfg "index_crumb"
    (match lang with `Fr -> "Index" | `En -> "Index" | `Pl -> "Indeks")

let html_search_placeholder ?(cfg = default) lang =
  override cfg "search_placeholder"
    (match lang with
    | `Fr -> "Rechercher pages, titres..."
    | `En -> "Search pages, headings..."
    | `Pl -> "Szukaj stron, nagłówków...")

let html_no_results ?(cfg = default) lang =
  override cfg "no_results"
    (match lang with
    | `Fr -> "Aucun résultat"
    | `En -> "No results"
    | `Pl -> "Brak wyników")

let status_frontmatter_keys = ["statut"; "status"]
let glossary_filenames = ["glossaire.md"; "glossary.md"; "slownik.md"]

let backlinks_summary ?(cfg = default) lang ~count =
  override_count cfg "backlinks" count
    (match lang with
    | `Fr -> Printf.sprintf "Pages qui référencent cette fiche (%d)" count
    | `En -> Printf.sprintf "Pages referencing this page (%d)" count
    | `Pl -> Printf.sprintf "Strony odwołujące się do tej strony (%d)" count)

let source_file_label ?(cfg = default) lang =
  override cfg "source_file"
    (match lang with
    | `Fr -> "Fichier source :"
    | `En -> "Source file:"
    | `Pl -> "Plik źródłowy:")

let last_updated lang ~date ~author ~hash =
  match lang with
  | `Fr ->
    Printf.sprintf "Dernière mise à jour le %s par %s — commit %s" date author
      hash
  | `En ->
    Printf.sprintf "Last updated on %s by %s — commit %s" date author hash
  | `Pl ->
    Printf.sprintf "Ostatnia aktualizacja %s przez %s — commit %s" date author
      hash
