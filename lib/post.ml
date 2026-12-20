open! Core

type metadata =
  { slug : Slug.t
  ; source_path : Rel_path.t
  ; title : string
  ; date : Date.t
  ; draft : bool
  ; featured : bool
  ; tags : Tag.t list
  }
[@@deriving sexp_of]

type article =
  { body : Markdown.t
  ; description : string option
  ; og_image : Rel_path.t option
  ; canonical_url : External_url.t option
  }

type content =
  | Article of article
  | External of External_url.t

type t =
  { metadata : metadata
  ; content : content
  }

let parse_tags fields =
  let open Or_error.Let_syntax in
  let%bind raw_tags = Frontmatter.Fields.optional_string_list fields "tags" in
  let%map parsed = List.map raw_tags ~f:Tag.of_string |> Or_error.combine_errors in
  List.dedup_and_sort parsed ~compare:Tag.compare
;;

let of_source_diagnostics (source : Source.t) =
  let diag ?field err = Diagnostic.of_error ~path:source.path ?field err in
  match Frontmatter.parse source.contents with
  | Error err -> Error [ diag ~field:"frontmatter" err ]
  | Ok split ->
    let fields = split.fields in
    let meta_and_external =
      let open Or_error.Let_syntax in
      let%map slug = Slug.of_string source.slug_raw
      and title = Frontmatter.Fields.required_string fields "title"
      and date = Frontmatter.Fields.required_date fields "date"
      and draft = Frontmatter.Fields.optional_bool fields "draft" ~default:false
      and featured = Frontmatter.Fields.optional_bool fields "featured" ~default:false
      and tags = parse_tags fields
      and is_external = Frontmatter.Fields.required_bool fields "external" in
      { slug; source_path = source.path; title; date; draft; featured; tags }, is_external
    in
    (match meta_and_external with
     | Error err -> Error [ diag err ]
     | Ok (metadata, true) ->
       (match Frontmatter.Fields.required_url fields "url" with
        | Ok url -> Ok { metadata; content = External url }
        | Error err -> Error [ diag ~field:"url" err ])
     | Ok (metadata, false) ->
       let article_fields =
         let open Or_error.Let_syntax in
         let%map description = Frontmatter.Fields.optional_string fields "description"
         and og_image = Frontmatter.Fields.optional_rel_path fields "ogImagePath"
         and canonical_url = Frontmatter.Fields.optional_url fields "canonicalUrl" in
         description, og_image, canonical_url
       in
       let body_res =
         Markdown.parse
           ~path:source.path
           ~body_start_line:split.body_start_line
           split.body
       in
       (match article_fields, body_res with
        | Ok (description, og_image, canonical_url), Ok body ->
          Ok
            { metadata; content = Article { body; description; og_image; canonical_url } }
        | Error err, Ok _ -> Error [ diag err ]
        | Ok _, Error diags -> Error diags
        | Error err, Error diags -> Error (Diagnostic.sort (diag err :: diags))))
;;

let of_source (source : Source.t) =
  let open Or_error.Let_syntax in
  let tag_source err =
    Or_error.tag_s
      err
      ~tag:[%message "invalid blog post" ~path:(source.path : Rel_path.t)]
  in
  (let%bind split = Frontmatter.parse source.contents in
   let fields = split.fields in
   let%bind metadata =
     let%map slug = Slug.of_string source.slug_raw
     and title = Frontmatter.Fields.required_string fields "title"
     and date = Frontmatter.Fields.required_date fields "date"
     and draft = Frontmatter.Fields.optional_bool fields "draft" ~default:false
     and featured = Frontmatter.Fields.optional_bool fields "featured" ~default:false
     and tags = parse_tags fields in
     { slug; source_path = source.path; title; date; draft; featured; tags }
   and is_external = Frontmatter.Fields.required_bool fields "external" in
   let%map content =
     if is_external
     then (
       let%map url = Frontmatter.Fields.required_url fields "url" in
       External url)
     else (
       let%map description = Frontmatter.Fields.optional_string fields "description"
       and og_image = Frontmatter.Fields.optional_rel_path fields "ogImagePath"
       and canonical_url = Frontmatter.Fields.optional_url fields "canonicalUrl"
       and body =
         match
           Markdown.parse
             ~path:source.path
             ~body_start_line:split.body_start_line
             split.body
         with
         | Ok md -> Ok md
         | Error diags -> Error (Diagnostic.to_error diags)
       in
       Article { body; description; og_image; canonical_url })
   in
   { metadata; content })
  |> tag_source
;;

let slug t = t.metadata.slug
let title t = t.metadata.title
let date t = t.metadata.date
let draft t = t.metadata.draft
let featured t = t.metadata.featured
let tags t = t.metadata.tags

let destination t =
  match t.content with
  | Article _ -> Route.Article t.metadata.slug
  | External url -> Route.External url
;;

let compare_newest_first a b =
  match Date.compare b.metadata.date a.metadata.date with
  | 0 -> Slug.compare a.metadata.slug b.metadata.slug
  | cmp -> cmp
;;
