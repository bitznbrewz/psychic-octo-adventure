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
  ; anchor_ids : String.Set.t
  ; links : link_ref list
  }

(* IDs already present in page_shell / home_page templates so Markdown headings and
   footnotes never collide with layout DOM IDs. *)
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

type footnote_entry =
  { fn_id : string
  ; ref_ids_rev : string list ref
  ; ref_count : int ref
  ; footnote : Cmarkit.Block.Footnote.t
  ; defs : Cmarkit.Label.defs
  ; scope_footnotes : (string, footnote_entry * string) Hashtbl.t
  ; body_start_line : int
  }

type render_state =
  { path : Rel_path.t option
  ; seen_ids : String.Set.t ref
  ; heading_ids : String.Set.t ref
  ; footnote_ids : String.Set.t ref
  ; links_rev : link_ref list ref
  ; diags_rev : Diagnostic.t list ref
  ; footnote_count : int ref
  ; pending_footnotes : footnote_entry Queue.t
  }

let allocate_unique_id state base_id =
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
  unique_id
;;

let allocate_heading_id state raw_id =
  let base_id =
    match raw_id with
    | Some s ->
      let trimmed = String.strip s in
      if String.is_empty trimmed then "section" else trimmed
    | None -> "section"
  in
  let id = allocate_unique_id state base_id in
  state.heading_ids := Set.add !(state.heading_ids) id;
  id
;;

let make_footnote_base_id label_key =
  let stripped = String.lstrip label_key ~drop:(Char.equal '^') in
  let slug =
    String.map stripped ~f:(function
      | ('a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '-' | '_') as c -> Char.lowercase c
      | _ -> '-')
  in
  if String.is_empty slug then "fn" else "fn-" ^ slug
;;

let rec render_doc_with_state ~state ~scope_footnotes ~body_start_line ~emit_endnotes doc =
  let defs = Cmarkit.Doc.defs doc in
  let record_link ~is_image meta target =
    let line = meta_line ~body_start_line meta in
    state.links_rev := { target; line; is_image } :: !(state.links_rev)
  in
  let inline ctx = function
    | Cmarkit.Inline.Link (link, meta) ->
      let cur_defs = Cmarkit_renderer.Context.get_defs ctx in
      (match Cmarkit.Inline.Link.reference_definition cur_defs link with
       | Some (Cmarkit.Link_definition.Def (ld, _)) ->
         let target =
           Option.value_map (Cmarkit.Link_definition.dest ld) ~default:"" ~f:fst
         in
         record_link ~is_image:false meta target;
         false
       | Some (Cmarkit.Block.Footnote.Def (fn, _)) ->
         (* Coordinate footnote and backlink IDs through the shared document allocator so
            footnotes inside main content and callouts never collide with each other or
            with Markdown headings. *)
         let label_key =
           Cmarkit.Inline.Link.referenced_label link
           |> Option.value_map ~default:"fn" ~f:Cmarkit.Label.key
         in
         let entry, text_label =
           match Hashtbl.find scope_footnotes label_key with
           | Some existing -> existing
           | None ->
             let fn_id = allocate_unique_id state (make_footnote_base_id label_key) in
             state.footnote_ids := Set.add !(state.footnote_ids) fn_id;
             incr state.footnote_count;
             let idx_str = Int.to_string !(state.footnote_count) in
             let entry =
               { fn_id
               ; ref_ids_rev = ref []
               ; ref_count = ref 0
               ; footnote = fn
               ; defs
               ; scope_footnotes
               ; body_start_line
               }
             in
             Queue.enqueue state.pending_footnotes entry;
             let pair = entry, idx_str in
             Hashtbl.set scope_footnotes ~key:label_key ~data:pair;
             pair
         in
         incr entry.ref_count;
         let ref_id =
           allocate_unique_id state (sprintf "ref-%d-%s" !(entry.ref_count) entry.fn_id)
         in
         state.footnote_ids := Set.add !(state.footnote_ids) ref_id;
         entry.ref_ids_rev := ref_id :: !(entry.ref_ids_rev);
         let buf = Cmarkit_renderer.Context.buffer ctx in
         let is_full_ref =
           match Cmarkit.Inline.Link.reference link with
           | `Ref (`Full, _, _) -> true
           | _ -> false
         in
         if is_full_ref
         then (
           Buffer.add_string buf "<a href=\"#";
           escape_attr buf entry.fn_id;
           Buffer.add_string buf "\" id=\"";
           escape_attr buf ref_id;
           Buffer.add_string buf "\" role=\"doc-noteref\">";
           Cmarkit_renderer.Context.inline ctx (Cmarkit.Inline.Link.text link);
           Buffer.add_string buf "</a>")
         else (
           Buffer.add_string buf "<sup><a href=\"#";
           escape_attr buf entry.fn_id;
           Buffer.add_string buf "\" id=\"";
           escape_attr buf ref_id;
           Buffer.add_string buf "\" role=\"doc-noteref\" class=\"fn-label\">";
           escape_attr buf text_label;
           Buffer.add_string buf "</a></sup>");
         true
       | None | Some _ -> false)
    | Cmarkit.Inline.Image (link, meta) ->
      let cur_defs = Cmarkit_renderer.Context.get_defs ctx in
      (match Cmarkit.Inline.Link.reference_definition cur_defs link with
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
           render_doc_with_state
             ~state
             ~scope_footnotes:(Hashtbl.create (module String))
             ~body_start_line:(line + 1)
             ~emit_endnotes:false
             inner_doc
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
  let main_html = Cmarkit_renderer.doc_to_string renderer doc in
  if (not emit_endnotes) || Queue.is_empty state.pending_footnotes
  then main_html
  else (
    (* Phase A: drain the FIFO queue of referenced footnotes (including nested references)
       before emitting backlinks so ref_ids are complete and cycles terminate cleanly in
       O(n) time. *)
    let rendered_bodies_rev = ref [] in
    while not (Queue.is_empty state.pending_footnotes) do
      let entry = Queue.dequeue_exn state.pending_footnotes in
      let fn_doc =
        Cmarkit.Doc.make ~defs:entry.defs (Cmarkit.Block.Footnote.block entry.footnote)
      in
      let fn_html =
        render_doc_with_state
          ~state
          ~scope_footnotes:entry.scope_footnotes
          ~body_start_line:entry.body_start_line
          ~emit_endnotes:false
          fn_doc
      in
      rendered_bodies_rev := (entry, fn_html) :: !rendered_bodies_rev
    done;
    (* Phase B: emit unified endnotes section with finalized backlinks. *)
    let buf = Buffer.create (String.length main_html + 256) in
    Buffer.add_string buf main_html;
    Buffer.add_string buf "<section role=\"doc-endnotes\"><ol>\n";
    List.iter (List.rev !rendered_bodies_rev) ~f:(fun (entry, fn_html) ->
      Buffer.add_string buf "<li id=\"";
      escape_attr buf entry.fn_id;
      Buffer.add_string buf "\">\n";
      Buffer.add_string buf fn_html;
      Buffer.add_string buf "<span>";
      let ref_ids = List.rev !(entry.ref_ids_rev) in
      let multi = !(entry.ref_count) > 1 in
      List.iteri ref_ids ~f:(fun idx ref_id ->
        Buffer.add_string buf "<a href=\"#";
        escape_attr buf ref_id;
        Buffer.add_string buf "\" role=\"doc-backlink\" class=\"fn-label\">↩";
        if multi then Buffer.add_string buf (sprintf "<sup>%d</sup>" (idx + 1));
        Buffer.add_string buf "</a>");
      Buffer.add_string buf "</span></li>\n");
    Buffer.add_string buf "</ol></section>\n";
    Buffer.contents buf)
;;

let analyze ?path ~body_start_line raw =
  let doc = Cmarkit.Doc.of_string ~locs:true ~heading_auto_ids:true ~strict:false raw in
  let state =
    { path
    ; seen_ids = ref reserved_template_ids
    ; heading_ids = ref String.Set.empty
    ; footnote_ids = ref String.Set.empty
    ; links_rev = ref []
    ; diags_rev = ref []
    ; footnote_count = ref 0
    ; pending_footnotes = Queue.create ()
    }
  in
  let html =
    render_doc_with_state
      ~state
      ~scope_footnotes:(Hashtbl.create (module String))
      ~body_start_line
      ~emit_endnotes:true
      doc
  in
  let heading_ids = !(state.heading_ids) in
  let anchor_ids = Set.union heading_ids !(state.footnote_ids) in
  let analyzed = { html; heading_ids; anchor_ids; links = List.rev !(state.links_rev) } in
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
let anchor_ids (t : t) = t.anchor_ids
let links (t : t) = t.links
let to_html_string (t : t) = t.html
