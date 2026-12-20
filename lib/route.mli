open! Core

(** Logical destinations in the site, kept distinct from filesystem paths. *)
type t =
  | Home
  | Blog_index
  | Article of Slug.t
  | Tags_index
  | Tag of Tag.t
  | Rss
  | Static of Rel_path.t
  | Fragment of string
  | External of External_url.t
[@@deriving compare, equal, sexp_of]

(** Renders an [href] attribute value suitable for HTML links. *)
val to_href : t -> string

(** Renders an absolute canonical URL against [base_url]. *)
val to_canonical_url : base_url:External_url.t -> t -> string

(** Renders the exact canonical permalink for an article without a trailing slash,
    matching the live RSS GUID convention ([https://bitznbrewz.xyz/blog/<slug>]). *)
val article_permalink : base_url:External_url.t -> Slug.t -> string

(** Maps internal routes to their relative file path under the output directory. *)
val to_output_path : t -> Rel_path.t option
