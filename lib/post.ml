open! Core

type metadata =
  { slug : Slug.t
  ; title : string
  ; date : Date.t
  ; draft : bool
  ; featured : bool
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
     and featured = Frontmatter.Fields.optional_bool fields "featured" ~default:false in
     { slug; title; date; draft; featured }
   and is_external = Frontmatter.Fields.required_bool fields "external" in
   let%map content =
     if is_external
     then (
       let%map url = Frontmatter.Fields.required_url fields "url" in
       External url)
     else (
       let%map description = Frontmatter.Fields.optional_string fields "description"
       and og_image = Frontmatter.Fields.optional_rel_path fields "ogImagePath"
       and canonical_url = Frontmatter.Fields.optional_url fields "canonicalUrl" in
       Article
         { body = Markdown.of_string split.body; description; og_image; canonical_url })
   in
   { metadata; content })
  |> tag_source
;;

let slug t = t.metadata.slug
let title t = t.metadata.title
let date t = t.metadata.date
let draft t = t.metadata.draft
let featured t = t.metadata.featured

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
