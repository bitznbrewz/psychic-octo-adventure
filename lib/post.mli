open! Core

(** A validated blog entry: either an internal Markdown article or an external link. *)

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

val of_source : Source.t -> t Or_error.t
val slug : t -> Slug.t
val title : t -> string
val date : t -> Date.t
val draft : t -> bool
val featured : t -> bool
val destination : t -> Route.t

(** Deterministic publication order: newest date first, breaking ties by slug ascending. *)
val compare_newest_first : t -> t -> int
