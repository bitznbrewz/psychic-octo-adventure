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

type checkable_article =
  { source_path : Rel_path.t
  ; slug : Slug.t
  ; draft : bool
  ; body : Markdown.t
  ; og_image : Rel_path.t option
  }

type analyzed =
  { source_path : Rel_path.t
  ; slug : Slug.t option
  ; draft : bool option
  ; tags : Tag.t list option
  ; is_external : bool option
  ; post : t option
  ; checkable_article : checkable_article option
  ; diagnostics : Diagnostic.t list
  }

let parse_tags fields =
  let open Or_error.Let_syntax in
  let%bind raw_tags = Frontmatter.Fields.optional_string_list fields "tags" in
  let%map parsed = List.map raw_tags ~f:Tag.of_string |> Or_error.combine_errors in
  List.dedup_and_sort parsed ~compare:Tag.compare
;;

let analyze_source (source : Source.t) =
  let diag ?field err = Diagnostic.of_error ~path:source.path ?field err in
  let slug_res = Slug.of_string source.slug_raw in
  let slug_opt = Or_error.ok slug_res in
  match Frontmatter.parse source.contents with
  | Error err ->
    let diags =
      (match slug_res with
       | Ok _ -> []
       | Error slug_err -> [ diag ~field:"slug" slug_err ])
      @ [ diag ~field:"frontmatter" err ]
    in
    { source_path = source.path
    ; slug = slug_opt
    ; draft = None
    ; tags = None
    ; is_external = None
    ; post = None
    ; checkable_article = None
    ; diagnostics = Diagnostic.sort diags
    }
  | Ok split ->
    let fields = split.fields in
    let title_res = Frontmatter.Fields.required_string fields "title" in
    let date_res = Frontmatter.Fields.required_date fields "date" in
    let draft_res = Frontmatter.Fields.optional_bool fields "draft" ~default:false in
    let featured_res =
      Frontmatter.Fields.optional_bool fields "featured" ~default:false
    in
    let tags_res = parse_tags fields in
    let external_res = Frontmatter.Fields.required_bool fields "external" in
    let collect_err field = function
      | Ok _ -> None
      | Error err -> Some (diag ~field err)
    in
    let base_diags =
      List.filter_opt
        [ collect_err "slug" slug_res
        ; collect_err "title" title_res
        ; collect_err "date" date_res
        ; collect_err "draft" draft_res
        ; collect_err "featured" featured_res
        ; collect_err "tags" tags_res
        ; collect_err "external" external_res
        ]
    in
    let draft_opt = Or_error.ok draft_res in
    let tags_opt = Or_error.ok tags_res in
    (match external_res with
     | Ok true ->
       let url_res = Frontmatter.Fields.required_url fields "url" in
       let url_diags = Option.to_list (collect_err "url" url_res) in
       let diagnostics = Diagnostic.sort (base_diags @ url_diags) in
       let post =
         match
           slug_res, title_res, date_res, draft_res, featured_res, tags_res, url_res
         with
         | Ok slug, Ok title, Ok date, Ok draft, Ok featured, Ok tags, Ok url ->
           let metadata =
             { slug; source_path = source.path; title; date; draft; featured; tags }
           in
           Some { metadata; content = External url }
         | _ -> None
       in
       { source_path = source.path
       ; slug = slug_opt
       ; draft = draft_opt
       ; tags = tags_opt
       ; is_external = Some true
       ; post
       ; checkable_article = None
       ; diagnostics
       }
     | Ok false ->
       let desc_res = Frontmatter.Fields.optional_string fields "description" in
       let og_res = Frontmatter.Fields.optional_rel_path fields "ogImagePath" in
       let canon_res = Frontmatter.Fields.optional_url fields "canonicalUrl" in
       let article_field_diags =
         List.filter_opt
           [ collect_err "description" desc_res
           ; collect_err "ogImagePath" og_res
           ; collect_err "canonicalUrl" canon_res
           ]
       in
       let body, body_diags =
         Markdown.analyze
           ~path:source.path
           ~body_start_line:split.body_start_line
           split.body
       in
       let diagnostics =
         Diagnostic.sort (base_diags @ article_field_diags @ body_diags)
       in
       (* Retain independently link-checkable article data whenever slug and draft
          visibility are known, even if unrelated metadata like description/date failed. *)
       let checkable_article =
         match slug_res, draft_res with
         | Ok slug, Ok draft ->
           Some
             { source_path = source.path
             ; slug
             ; draft
             ; body
             ; og_image = Option.join (Or_error.ok og_res)
             }
         | _ -> None
       in
       let post =
         match
           ( slug_res
           , title_res
           , date_res
           , draft_res
           , featured_res
           , tags_res
           , desc_res
           , og_res
           , canon_res )
         with
         | ( Ok slug
           , Ok title
           , Ok date
           , Ok draft
           , Ok featured
           , Ok tags
           , Ok description
           , Ok og_image
           , Ok canonical_url ) ->
           let metadata =
             { slug; source_path = source.path; title; date; draft; featured; tags }
           in
           Some
             { metadata
             ; content = Article { body; description; og_image; canonical_url }
             }
         | _ -> None
       in
       { source_path = source.path
       ; slug = slug_opt
       ; draft = draft_opt
       ; tags = tags_opt
       ; is_external = Some false
       ; post
       ; checkable_article
       ; diagnostics
       }
     | Error _ ->
       { source_path = source.path
       ; slug = slug_opt
       ; draft = draft_opt
       ; tags = tags_opt
       ; is_external = None
       ; post = None
       ; checkable_article = None
       ; diagnostics = Diagnostic.sort base_diags
       })
;;

let of_source_diagnostics source =
  let analyzed = analyze_source source in
  match analyzed.post, analyzed.diagnostics with
  | Some post, [] -> Ok post
  | _, diags -> Error diags
;;

let of_source source =
  match of_source_diagnostics source with
  | Ok post -> Ok post
  | Error diags ->
    Error
      (Error.tag_s
         (Diagnostic.to_error diags)
         ~tag:[%message "invalid blog post" ~path:(source.path : Rel_path.t)])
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
