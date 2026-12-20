open! Core

(** A validated blog entry: either an internal Markdown article or an external link. *)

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

(** Independently link-checkable article data retained whenever [slug], [external: false],
    and [draft] visibility are known — even if other metadata fields (like [description]
    or [date]) failed validation. *)
type checkable_article =
  { source_path : Rel_path.t
  ; slug : Slug.t
  ; draft : bool
  ; body : Markdown.t
  ; og_image : Rel_path.t option
  }

(** Partial analysis outcome retaining slug, draft visibility, parsed tags, independently
    checkable article data, and (when all metadata is valid) the complete post. *)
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

val analyze_source : Source.t -> analyzed
val of_source : Source.t -> t Or_error.t
val of_source_diagnostics : Source.t -> (t, Diagnostic.t list) Result.t
val slug : t -> Slug.t
val title : t -> string
val date : t -> Date.t
val draft : t -> bool
val featured : t -> bool
val tags : t -> Tag.t list
val destination : t -> Route.t

(** Deterministic publication order: newest date first, breaking ties by slug ascending. *)
val compare_newest_first : t -> t -> int
