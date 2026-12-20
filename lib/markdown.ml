open! Core

type link_ref =
  { target : string
  ; line : int
  ; is_image : bool
  }
[@@deriving compare, equal, sexp_of]

type t =
  { html : string
  ; heading_ids : String.Set.t
  ; links : link_ref list
  }

(* IDs already present in page_shell / home_page templates so Markdown headings never
   collide with layout DOM IDs. *)
let reserved_template_ids =
  String.Set.of_list [ "main"; "theme-toggle"; "orrery-canvas"; "orrery-portal" ]
;;

let code_lines_to_string lines = List.map lines ~f:fst |> String.concat ~sep:"\n"

let meta_line ~body_start_line meta =
  let loc = Cmarkit.Meta.textloc meta in
  if Cmarkit.Textloc.is_none loc
  then body_start_line
  else (
    let first_line, _ = Cmarkit.Textloc.first_line loc in
    body_start_line + first_line - 1)
;;

let escape_attr buf s =
  String.iter s ~f:(function
    | '&' -> Buffer.add_string buf "&amp;"
    | '<' -> Buffer.add_string buf "&lt;"
    | '>' -> Buffer.add_string buf "&gt;"
    | '"' -> Buffer.add_string buf "&quot;"
    | '\'' -> Buffer.add_string buf "&#39;"
    | c -> Buffer.add_char buf c)
;;

type render_state =
  { path : Rel_path.t option
  ; seen_ids : String.Set.t ref
  ; heading_ids : String.Set.t ref
  ; links_rev : link_ref list ref
  ; diags_rev : Diagnostic.t list ref
  }

let allocate_heading_id state raw_id =
  let base_id =
    match raw_id with
    | Some s ->
      let trimmed = String.strip s in
      if String.is_empty trimmed then "section" else trimmed
    | None -> "section"
  in
  let unique_id =
    if not (Set.mem !(state.seen_ids) base_id)
    then base_id
    else (
      let rec pick k =
        let candidate = sprintf "%s-%d" base_id k in
        if Set.mem !(state.seen_ids) candidate then pick (k + 1) else candidate
      in
      pick 2)
  in
  state.seen_ids := Set.add !(state.seen_ids) unique_id;
  state.heading_ids := Set.add !(state.heading_ids) unique_id;
  unique_id
;;

let rec render_doc_with_state ~state ~body_start_line doc =
  let record_link ~is_image meta target =
    let line = meta_line ~body_start_line meta in
    state.links_rev := { target; line; is_image } :: !(state.links_rev)
  in
  let inline ctx = function
    | Cmarkit.Inline.Link (link, meta) ->
      let defs = Cmarkit_renderer.Context.get_defs ctx in
      (match Cmarkit.Inline.Link.reference_definition defs link with
       | Some (Cmarkit.Link_definition.Def (ld, _)) ->
         let target =
           Option.value_map (Cmarkit.Link_definition.dest ld) ~default:"" ~f:fst
         in
         record_link ~is_image:false meta target
       | Some (Cmarkit.Block.Footnote.Def _) | None | Some _ -> ());
      false
    | Cmarkit.Inline.Image (link, meta) ->
      let defs = Cmarkit_renderer.Context.get_defs ctx in
      (match Cmarkit.Inline.Link.reference_definition defs link with
       | Some (Cmarkit.Link_definition.Def (ld, _)) ->
         let target =
           Option.value_map (Cmarkit.Link_definition.dest ld) ~default:"" ~f:fst
         in
         record_link ~is_image:true meta target
       | _ -> ());
      false
    | Cmarkit.Inline.Autolink (al, meta) ->
      if not (Cmarkit.Inline.Autolink.is_email al)
      then record_link ~is_image:false meta (fst (Cmarkit.Inline.Autolink.link al));
      false
    | _ -> false
  in
  let block ctx = function
    | Cmarkit.Block.Heading (heading, _) ->
      let buf = Cmarkit_renderer.Context.buffer ctx in
      let level = Int.to_string (Cmarkit.Block.Heading.level heading) in
      let raw_id =
        match Cmarkit.Block.Heading.id heading with
        | Some (`Auto id | `Id id) -> Some id
        | None -> None
      in
      let id = allocate_heading_id state raw_id in
      Buffer.add_string buf "<h";
      Buffer.add_string buf level;
      Buffer.add_string buf " id=\"";
      escape_attr buf id;
      Buffer.add_string buf "\"><a class=\"anchor\" aria-hidden=\"true\" href=\"#";
      escape_attr buf id;
      Buffer.add_string buf "\"></a>";
      Cmarkit_renderer.Context.inline ctx (Cmarkit.Block.Heading.inline heading);
      Buffer.add_string buf "</h";
      Buffer.add_string buf level;
      Buffer.add_string buf ">\n";
      true
    | Cmarkit.Block.Code_block (cb, meta) ->
      let buf = Cmarkit_renderer.Context.buffer ctx in
      let line = meta_line ~body_start_line meta in
      let info_opt =
        Option.bind (Cmarkit.Block.Code_block.info_string cb) ~f:(fun (s, _) ->
          Cmarkit.Block.Code_block.language_of_info_string s)
      in
      let code = code_lines_to_string (Cmarkit.Block.Code_block.code cb) in
      (match info_opt with
       | Some ("print-spec", _) ->
         (match Custom_block.Print_spec.parse code with
          | Ok spec -> Buffer.add_string buf (Custom_block.Print_spec.render_html spec)
          | Error err ->
            state.diags_rev
            := Diagnostic.of_error ?path:state.path ~line ~field:"print-spec" err
               :: !(state.diags_rev);
            Buffer.add_string
              buf
              (Highlight.render_code_block ~language:(Some "yaml") ~code))
       | Some ("vlan-table", _) ->
         (match Custom_block.Vlan_table.parse code with
          | Ok table -> Buffer.add_string buf (Custom_block.Vlan_table.render_html table)
          | Error err ->
            state.diags_rev
            := Diagnostic.of_error ?path:state.path ~line ~field:"vlan-table" err
               :: !(state.diags_rev);
            Buffer.add_string
              buf
              (Highlight.render_code_block ~language:(Some "yaml") ~code))
       | Some ("callout", rest) ->
         let kind_arg = if String.is_empty (String.strip rest) then None else Some rest in
         let kind =
           match Custom_block.Callout.parse_kind kind_arg with
           | Ok k -> k
           | Error err ->
             state.diags_rev
             := Diagnostic.of_error ?path:state.path ~line ~field:"callout" err
                :: !(state.diags_rev);
             Custom_block.Callout.Note
         in
         let inner_doc =
           Cmarkit.Doc.of_string ~locs:true ~heading_auto_ids:true ~strict:false code
         in
         let body_html =
           render_doc_with_state ~state ~body_start_line:(line + 1) inner_doc
         in
         Buffer.add_string buf (Custom_block.Callout.render_html ~kind ~body_html)
       | Some (lang, _) ->
         Buffer.add_string buf (Highlight.render_code_block ~language:(Some lang) ~code)
       | None -> Buffer.add_string buf (Highlight.render_code_block ~language:None ~code));
      true
    | _ -> false
  in
  let renderer =
    Cmarkit_renderer.compose
      (Cmarkit_html.renderer ~safe:true ())
      (Cmarkit_renderer.make ~inline ~block ())
  in
  Cmarkit_renderer.doc_to_string renderer doc
;;

let analyze ?path ~body_start_line raw =
  let doc = Cmarkit.Doc.of_string ~locs:true ~heading_auto_ids:true ~strict:false raw in
  let state =
    { path
    ; seen_ids = ref reserved_template_ids
    ; heading_ids = ref String.Set.empty
    ; links_rev = ref []
    ; diags_rev = ref []
    }
  in
  let html = render_doc_with_state ~state ~body_start_line doc in
  let analyzed =
    { html; heading_ids = !(state.heading_ids); links = List.rev !(state.links_rev) }
  in
  analyzed, Diagnostic.sort !(state.diags_rev)
;;

let parse ?path ~body_start_line raw =
  let md, diags = analyze ?path ~body_start_line raw in
  if List.is_empty diags then Ok md else Error diags
;;

let of_string raw =
  match parse ~body_start_line:1 raw with
  | Ok t -> Ok t
  | Error diags -> Error (Diagnostic.to_error diags)
;;

let heading_ids (t : t) = t.heading_ids
let links (t : t) = t.links
let to_html_string (t : t) = t.html
