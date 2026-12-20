open! Core

type link_ref =
  { target : string
  ; line : int
  ; is_image : bool
  }
[@@deriving compare, equal, sexp_of]

type t =
  { doc : Cmarkit.Doc.t
  ; heading_ids : String.Set.t
  ; links : link_ref list
  }

let code_lines_to_string lines = List.map lines ~f:fst |> String.concat ~sep:"\n"

let meta_line ~body_start_line meta =
  let loc = Cmarkit.Meta.textloc meta in
  if Cmarkit.Textloc.is_none loc
  then body_start_line
  else (
    let first_line, _ = Cmarkit.Textloc.first_line loc in
    body_start_line + first_line - 1)
;;

let deduplicate_headings doc =
  let counts = Hashtbl.create (module String) in
  let seen_ids = ref String.Set.empty in
  let block _mapper = function
    | Cmarkit.Block.Heading (heading, meta) ->
      let raw_id =
        match Cmarkit.Block.Heading.id heading with
        | Some (`Auto id | `Id id) -> Some id
        | None -> None
      in
      let updated_heading =
        match raw_id with
        | None -> heading
        | Some base_id ->
          let unique_id =
            match Hashtbl.find counts base_id with
            | None ->
              Hashtbl.set counts ~key:base_id ~data:1;
              base_id
            | Some n ->
              let rec pick k =
                let candidate = sprintf "%s-%d" base_id k in
                if Set.mem !seen_ids candidate then pick (k + 1) else k, candidate
              in
              let next_k, candidate = pick (n + 1) in
              Hashtbl.set counts ~key:base_id ~data:next_k;
              candidate
          in
          seen_ids := Set.add !seen_ids unique_id;
          Cmarkit.Block.Heading.make
            ~id:(`Id unique_id)
            ~layout:(Cmarkit.Block.Heading.layout heading)
            ~level:(Cmarkit.Block.Heading.level heading)
            (Cmarkit.Block.Heading.inline heading)
      in
      Cmarkit.Mapper.ret (Cmarkit.Block.Heading (updated_heading, meta))
    | _ -> Cmarkit.Mapper.default
  in
  let mapper = Cmarkit.Mapper.make ~block () in
  let doc = Cmarkit.Mapper.map_doc mapper doc in
  doc, !seen_ids
;;

let extract_link_dest defs link =
  match Cmarkit.Inline.Link.reference_definition defs link with
  | Some (Cmarkit.Link_definition.Def (ld, _)) ->
    Option.map (Cmarkit.Link_definition.dest ld) ~f:fst
  | _ -> None
;;

let rec collect_links_and_validate_blocks ~path ~body_start_line doc =
  let defs = Cmarkit.Doc.defs doc in
  let links_rev = ref [] in
  let diags_rev = ref [] in
  let inline _folder () = function
    | Cmarkit.Inline.Link (link, meta) ->
      Option.iter (extract_link_dest defs link) ~f:(fun target ->
        let line = meta_line ~body_start_line meta in
        links_rev := { target; line; is_image = false } :: !links_rev);
      Cmarkit.Folder.default
    | Cmarkit.Inline.Image (link, meta) ->
      Option.iter (extract_link_dest defs link) ~f:(fun target ->
        let line = meta_line ~body_start_line meta in
        links_rev := { target; line; is_image = true } :: !links_rev);
      Cmarkit.Folder.default
    | _ -> Cmarkit.Folder.default
  in
  let block _folder () = function
    | Cmarkit.Block.Code_block (cb, meta) ->
      let line = meta_line ~body_start_line meta in
      let info_opt =
        Option.bind (Cmarkit.Block.Code_block.info_string cb) ~f:(fun (s, _) ->
          Cmarkit.Block.Code_block.language_of_info_string s)
      in
      let raw_body = code_lines_to_string (Cmarkit.Block.Code_block.code cb) in
      (match info_opt with
       | Some ("print-spec", _) ->
         (match Custom_block.Print_spec.parse raw_body with
          | Ok _ -> ()
          | Error err ->
            diags_rev
            := Diagnostic.of_error ?path ~line ~field:"print-spec" err :: !diags_rev)
       | Some ("vlan-table", _) ->
         (match Custom_block.Vlan_table.parse raw_body with
          | Ok _ -> ()
          | Error err ->
            diags_rev
            := Diagnostic.of_error ?path ~line ~field:"vlan-table" err :: !diags_rev)
       | Some ("callout", rest) ->
         let kind_arg = if String.is_empty (String.strip rest) then None else Some rest in
         (match Custom_block.Callout.parse_kind kind_arg with
          | Error err ->
            diags_rev
            := Diagnostic.of_error ?path ~line ~field:"callout" err :: !diags_rev
          | Ok _ ->
            let inner_doc =
              Cmarkit.Doc.of_string
                ~locs:true
                ~heading_auto_ids:false
                ~strict:false
                raw_body
            in
            let inner_links, inner_diags =
              collect_links_and_validate_blocks
                ~path
                ~body_start_line:(line + 1)
                inner_doc
            in
            links_rev := List.rev_append inner_links !links_rev;
            diags_rev := List.rev_append inner_diags !diags_rev)
       | _ -> ());
      Cmarkit.Folder.ret ()
    | _ -> Cmarkit.Folder.default
  in
  let folder = Cmarkit.Folder.make ~inline ~block () in
  Cmarkit.Folder.fold_doc folder () doc;
  List.rev !links_rev, List.rev !diags_rev
;;

let parse ?path ~body_start_line raw =
  let raw_doc =
    Cmarkit.Doc.of_string ~locs:true ~heading_auto_ids:true ~strict:false raw
  in
  let doc, heading_ids = deduplicate_headings raw_doc in
  let links, diags = collect_links_and_validate_blocks ~path ~body_start_line doc in
  if List.is_empty diags
  then Ok { doc; heading_ids; links }
  else Error (Diagnostic.sort diags)
;;

let of_string raw =
  match parse ~body_start_line:1 raw with
  | Ok t -> Ok t
  | Error diags -> Error (Diagnostic.to_error diags)
;;

let heading_ids t = t.heading_ids
let links t = t.links

let rec render_doc doc =
  let custom_block ctx = function
    | Cmarkit.Block.Code_block (cb, _) ->
      let buf = Cmarkit_renderer.Context.buffer ctx in
      let info_opt =
        Option.bind (Cmarkit.Block.Code_block.info_string cb) ~f:(fun (s, _) ->
          Cmarkit.Block.Code_block.language_of_info_string s)
      in
      let code = code_lines_to_string (Cmarkit.Block.Code_block.code cb) in
      (match info_opt with
       | Some ("print-spec", _) ->
         (match Custom_block.Print_spec.parse code with
          | Ok spec -> Buffer.add_string buf (Custom_block.Print_spec.render_html spec)
          | Error _ ->
            Buffer.add_string
              buf
              (Highlight.render_code_block ~language:(Some "yaml") ~code))
       | Some ("vlan-table", _) ->
         (match Custom_block.Vlan_table.parse code with
          | Ok table -> Buffer.add_string buf (Custom_block.Vlan_table.render_html table)
          | Error _ ->
            Buffer.add_string
              buf
              (Highlight.render_code_block ~language:(Some "yaml") ~code))
       | Some ("callout", rest) ->
         let kind =
           let arg = if String.is_empty (String.strip rest) then None else Some rest in
           Custom_block.Callout.parse_kind arg
           |> Result.ok
           |> Option.value ~default:Custom_block.Callout.Note
         in
         let inner_doc =
           Cmarkit.Doc.of_string ~heading_auto_ids:false ~strict:false code
         in
         let body_html = render_doc inner_doc in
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
      (Cmarkit_renderer.make ~block:custom_block ())
  in
  Cmarkit_renderer.doc_to_string renderer doc
;;

let to_html_string t = render_doc t.doc
