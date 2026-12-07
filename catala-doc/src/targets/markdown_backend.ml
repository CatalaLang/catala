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

let escape_title_attr s = String.concat "&quot;" (String.split_on_char '"' s)

let encode_md_dest s =
  if not (String.contains s ' ') then s
  else String.concat "%20" (String.split_on_char ' ' s)

let max_backtick_run s =
  let n = String.length s in
  let rec loop i cur best =
    if i >= n then max cur best
    else if s.[i] = '`' then loop (i + 1) (cur + 1) best
    else loop (i + 1) 0 (max cur best)
  in
  loop 0 0 0

let render_code_span s =
  let n = String.length s in
  let run = max_backtick_run s in
  let delim = String.make (run + 1) '`' in
  let pad =
    n > 0
    && (s.[0] = '`'
       || s.[n - 1] = '`'
       || (run > 0 && (s.[0] = ' ' || s.[n - 1] = ' ')))
  in
  if pad then Printf.sprintf "%s %s %s" delim s delim
  else Printf.sprintf "%s%s%s" delim s delim

let yaml_scalar s = Yojson.Basic.to_string (`String s)

let frontmatter_title t =
  Printf.sprintf "---\ntitle: %s\n---\n\n" (yaml_scalar t)

let shields_color = function
  | `Valid -> "brightgreen"
  | `In_progress -> "orange"
  | `Draft -> "lightgrey"
  | `Obsolete -> "red"
  | `To_test -> "blue"

let escape_shields s =
  let buf = Buffer.create (String.length s + 8) in
  String.iter
    (function
      | '-' -> Buffer.add_string buf "--"
      | '_' -> Buffer.add_string buf "__"
      | ' ' -> Buffer.add_char buf '_'
      | '%' -> Buffer.add_string buf "%25"
      | '?' -> Buffer.add_string buf "%3F"
      | '#' -> Buffer.add_string buf "%23"
      | '/' -> Buffer.add_string buf "%2F"
      | c -> Buffer.add_char buf c)
    s;
  Buffer.contents buf

let normalize_shields_color c =
  let s = String.trim c in
  let stripped =
    if String.starts_with ~prefix:"#" s then String.sub s 1 (String.length s - 1)
    else s
  in
  escape_shields stripped

let shields_badge ~color ~key ~label ~kind =
  let col =
    match color with
    | Some c when String.trim c <> "" -> normalize_shields_color c
    | _ -> shields_color kind
  in
  Printf.sprintf "![%s](https://img.shields.io/badge/%s-%s-%s)" key
    (escape_shields key) (escape_shields label) col

let relative_path = Target.relative_path
let default_link_label = Doc_ir.default_link_label

let anchor_suffix = function
  | Some a when String.trim a <> "" -> "#" ^ String.trim a
  | _ -> ""

let render_relative_link ~current_slug ~target ~alias ~is_embed =
  let rel_dest to_slug =
    relative_path ~from_slug:current_slug ~to_slug |> encode_md_dest
  in
  let dest =
    match target with
    | Doc_ir.Internal_page { slug; anchor } ->
      rel_dest (slug ^ ".md") ^ anchor_suffix anchor
    | Doc_ir.Internal_asset { slug; fragment } ->
      rel_dest slug ^ anchor_suffix fragment
    | Doc_ir.Same_page_anchor a -> "#" ^ String.trim a
    | Doc_ir.External_url u -> encode_md_dest u
    | Doc_ir.Unresolved s -> rel_dest s
  in
  let label =
    match alias with
    | Some al when String.trim al <> "" -> String.trim al
    | _ -> default_link_label target
  in
  Printf.sprintf "%s[%s](%s)" (if is_embed then "!" else "") label dest

let render_relative_image ~current_slug ~target_slug ~alt ~title ~is_icon:_ =
  let rel = relative_path ~from_slug:current_slug ~to_slug:target_slug in
  let title_attr =
    match title with
    | Some t when String.trim t <> "" ->
      Printf.sprintf " \"%s\"" (escape_title_attr (String.trim t))
    | _ -> ""
  in
  Printf.sprintf "![%s](%s%s)" alt (encode_md_dest rel) title_attr

let quote_lines body =
  String.split_on_char '\n' (String.trim body)
  |> List.map (fun line -> if String.trim line = "" then ">" else "> " ^ line)
  |> String.concat "\n"

let html_abbr ~term ~definition ~is_code =
  let def = Target.escape_html definition in
  let term_html = Target.escape_html term in
  if is_code then
    Printf.sprintf "<abbr title=\"%s\"><code>%s</code></abbr>" def term_html
  else Printf.sprintf "<abbr title=\"%s\">%s</abbr>" def term_html

let source_link ~(ctx : Target.context) ~rel_src_path =
  match Target.source_blob_url ~ctx ~rel_src_path with
  | Some href -> Printf.sprintf "[`%s`](%s)" rel_src_path (encode_md_dest href)
  | None -> Printf.sprintf "`%s`" rel_src_path

let source_line ~(ctx : Target.context) ~prefix ~rel_src_path ~git_info =
  let lang = ctx.lang in
  let cfg = ctx.i18n in
  let link = source_link ~ctx ~rel_src_path in
  match git_info with
  | Some (info : Index.git_info) ->
    Printf.sprintf "%s**%s** %s *(%s)*\n" prefix
      (I18n.source_file_label ~cfg lang)
      link
      (I18n.last_updated lang ~date:info.date
         ~author:(Printf.sprintf "**%s**" info.author)
         ~hash:(Printf.sprintf "`%s`" info.hash))
  | None ->
    Printf.sprintf "%s**%s** %s\n" prefix
      (I18n.source_file_label ~cfg lang)
      link

let footer
    ~(ctx : Target.context)
    ~source_prefix
    ~backlinks_block
    ~backlinks
    ~rel_src_path
    ~git_info =
  let blocks = ["\n\n---\n"] in
  let blocks =
    match backlinks with
    | [] -> blocks
    | links -> blocks @ [backlinks_block ~cfg:ctx.i18n ~lang:ctx.lang links]
  in
  let source = source_line ~ctx ~prefix:source_prefix ~rel_src_path ~git_info in
  String.concat "\n" (blocks @ [source])

let linked_backlinks_block
    ~render_link
    ~render_details
    ~current_slug
    ~cfg
    ~lang
    links =
  let links_md =
    List.map
      (fun ({ slug; title } : Doc_ir.backlink) ->
        "- "
        ^ render_link ~current_slug
            ~target:(Doc_ir.Internal_page { slug; anchor = None })
            ~alias:(Some title) ~is_embed:false)
      links
    |> String.concat "\n"
  in
  let summary = I18n.backlinks_summary ~cfg lang ~count:(List.length links) in
  render_details ~open_:false ~summary ~body:links_md

let escape_md_cell s =
  let one_line =
    String.split_on_char '\n' s
    |> List.map String.trim
    |> List.filter (fun l -> l <> "")
    |> String.concat " "
  in
  String.concat "\\|" (String.split_on_char '|' one_line)

let render_pipe_table ~headers ~rows =
  let header_row = "| " ^ String.concat " | " headers ^ " |" in
  let sep_row =
    "| " ^ String.concat " | " (List.map (fun _ -> ":---") headers) ^ " |"
  in
  let body_rows =
    List.map (fun cols -> "| " ^ String.concat " | " cols ^ " |") rows
  in
  String.concat "\n" (header_row :: sep_row :: body_rows)

let collapse_blank_lines s =
  let rec loop in_fence prev_blank acc = function
    | [] -> List.rev acc |> String.concat "\n"
    | line :: rest ->
      let inside, next_fence = Md_scanner.step_fence in_fence line in
      if inside then loop next_fence false (line :: acc) rest
      else if line = "" && prev_blank then loop None true acc rest
      else loop None (line = "") (line :: acc) rest
  in
  loop None false [] (String.split_on_char '\n' s)

module type DIALECT = sig
  val render_title : string -> string

  val render_badge :
    color:string option ->
    key:string ->
    label:string ->
    kind:I18n.status_kind ->
    string

  val render_link :
    current_slug:string ->
    target:Doc_ir.link_target ->
    alias:string option ->
    is_embed:bool ->
    string

  val render_image :
    current_slug:string ->
    target_slug:string ->
    alt:string ->
    title:string option ->
    is_icon:bool ->
    string

  val render_toc : unit -> string

  val render_admonition :
    icons:string Catala_utils.String.Map.t ->
    kind:Doc_ir.admonition_kind ->
    adm_type:string ->
    title:string ->
    body:string ->
    string

  val render_details : open_:bool -> summary:string -> body:string -> string
  val render_abbr : term:string -> definition:string -> is_code:bool -> string

  val render_footer :
    ctx:Target.context ->
    current_slug:string ->
    backlinks:Doc_ir.backlink list ->
    rel_src_path:string ->
    git_info:Index.git_info option ->
    string

  val finalize :
    out_dir:Catala_utils.File.t -> pages:Target.page_info list -> string list
end

module Make (D : DIALECT) : Target.BACKEND = struct
  let file_ext = ".md"

  let rec render_inline ~current_slug = function
    | Doc_ir.Text s -> s
    | Doc_ir.Code_span s -> render_code_span s
    | Doc_ir.Code_fence s -> s
    | Doc_ir.Link { target; label; is_embed } ->
      let alias =
        match label with
        | [] -> None
        | inlines ->
          let rendered = render_inlines ~current_slug inlines in
          if String.trim rendered = "" then None else Some rendered
      in
      D.render_link ~current_slug ~target ~alias ~is_embed
    | Doc_ir.Image { target_slug; alt; title; is_icon } ->
      D.render_image ~current_slug ~target_slug ~alt ~title ~is_icon
    | Doc_ir.Abbr { term; definition; is_code } ->
      D.render_abbr ~term ~definition ~is_code
    | Doc_ir.Toc -> D.render_toc ()

  and render_inlines ~current_slug inlines =
    inlines |> List.map (render_inline ~current_slug) |> String.concat ""

  let rec render_block ~i18n ~lang ~icons ~current_slug = function
    | Doc_ir.Heading { level; title } ->
      let hashes = String.make (max 1 (min 6 level)) '#' in
      Printf.sprintf "%s %s\n\n" hashes title
    | Doc_ir.Prose inlines -> render_inlines ~current_slug inlines
    | Doc_ir.Code_block { is_metadata; code } ->
      let lang_tag = if is_metadata then "catala-metadata" else "catala" in
      let summary =
        if is_metadata then I18n.catala_metadata_summary ~cfg:i18n lang
        else I18n.catala_code_summary ~cfg:i18n lang
      in
      let fence = String.make (max 3 (max_backtick_run code + 1)) '`' in
      let fenced = Printf.sprintf "%s%s\n%s\n%s" fence lang_tag code fence in
      D.render_details ~open_:true ~summary ~body:fenced
    | Doc_ir.Admonition { kind; adm_type; title; body } ->
      let body_md =
        body
        |> List.map (render_block ~i18n ~lang ~icons ~current_slug)
        |> String.concat ""
        |> String.trim
      in
      "\n" ^ D.render_admonition ~icons ~kind ~adm_type ~title ~body:body_md
    | Doc_ir.Include (Doc_ir.Catala_include { target_slug; label }) ->
      let link =
        D.render_link ~current_slug
          ~target:(Doc_ir.Internal_page { slug = target_slug; anchor = None })
          ~alias:(Some label) ~is_embed:false
      in
      D.render_admonition ~icons ~kind:`Note ~adm_type:"info"
        ~title:(I18n.inclusion_label ~cfg:i18n lang)
        ~body:link
    | Doc_ir.Include (Doc_ir.Pdf_include { target_slug; filename; page }) ->
      let page_suffix =
        Option.fold ~none:""
          ~some:(fun p -> " " ^ I18n.pdf_page_label lang ~page:p)
          page
      in
      let body =
        match target_slug with
        | Some slug ->
          let fragment = Option.map (Printf.sprintf "page=%d") page in
          D.render_link ~current_slug
            ~target:(Doc_ir.Internal_asset { slug; fragment })
            ~alias:(Some (filename ^ page_suffix))
            ~is_embed:false
        | None -> Printf.sprintf "`%s`%s" filename page_suffix
      in
      D.render_admonition ~icons ~kind:`Note ~adm_type:"info"
        ~title:(I18n.pdf_document_label ~cfg:i18n lang)
        ~body
    | Doc_ir.Include (Doc_ir.Legislative_ref { text; is_url }) ->
      let body = if is_url then Printf.sprintf "[%s](%s)" text text else text in
      D.render_admonition ~icons ~kind:`Note ~adm_type:"info"
        ~title:(I18n.legislative_ref_label ~cfg:i18n lang)
        ~body
    | Doc_ir.Glossary_table entries ->
      let headers =
        [
          I18n.glossary_col_term ~cfg:i18n lang;
          I18n.glossary_col_definition ~cfg:i18n lang;
        ]
      in
      let rows =
        List.map
          (fun (term, def) ->
            [Printf.sprintf "**%s**" (escape_md_cell term); escape_md_cell def])
          entries
      in
      render_pipe_table ~headers ~rows ^ "\n\n"

  let render_usages ~i18n ~lang ~current_slug usages =
    if usages = [] then ""
    else
      let items =
        List.map
          (fun (u : Doc_ir.usage) ->
            let mod_md =
              match u.target_slug with
              | Some slug ->
                D.render_link ~current_slug
                  ~target:(Doc_ir.Internal_page { slug; anchor = None })
                  ~alias:(Some u.module_name) ~is_embed:false
              | None -> Printf.sprintf "`%s`" u.module_name
            in
            match u.alias with
            | Some alias ->
              Printf.sprintf "- %s *(%s `%s`)*" mod_md (I18n.alias_word lang)
                alias
            | None -> Printf.sprintf "- %s" mod_md)
          usages
      in
      let summary =
        I18n.imports_summary ~cfg:i18n lang ~count:(List.length usages)
      in
      D.render_details ~open_:false ~summary ~body:(String.concat "\n" items)
      ^ "\n"

  let emit ~ctx (doc : Doc_ir.document) =
    let i18n = ctx.Target.i18n in
    let title_block =
      match doc.title with Some t -> D.render_title t | None -> ""
    in
    let badge_block =
      match doc.status with
      | None -> ""
      | Some { key; label; kind } ->
        let color = I18n.status_color ~cfg:i18n kind in
        D.render_badge ~color ~key ~label ~kind ^ "\n\n"
    in
    let usages_block =
      render_usages ~i18n ~lang:doc.lang ~current_slug:doc.current_slug
        doc.usages
    in
    let body_block =
      doc.blocks
      |> List.map
           (render_block ~i18n ~lang:doc.lang ~icons:ctx.Target.admonition_icons
              ~current_slug:doc.current_slug)
      |> String.concat "\n"
      |> fun s ->
      let len = String.length s in
      let rec skip i =
        if i < len && (s.[i] = '\n' || s.[i] = '\r') then skip (i + 1) else i
      in
      let idx = skip 0 in
      String.sub s idx (len - idx)
    in
    let file_ctx = { ctx with Target.lang = doc.lang } in
    let footer_block =
      D.render_footer ~ctx:file_ctx ~current_slug:doc.current_slug
        ~backlinks:doc.backlinks ~rel_src_path:doc.rel_src_path
        ~git_info:doc.git_info
    in
    collapse_blank_lines
      (title_block ^ badge_block ^ usages_block ^ body_block ^ footer_block)

  let finalize ~ctx:_ ~out_dir ~pages = D.finalize ~out_dir ~pages
end
