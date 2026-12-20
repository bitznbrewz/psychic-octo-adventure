open! Core

(** Validated, indexed site content enforcing slug uniqueness and publication policy. *)
type t

val create : ?include_drafts:bool -> posts:Post.t list -> unit -> t Or_error.t

(** All publishable posts (both internal articles and external links), newest first. *)
val published_posts : t -> Post.t list

(** Only publishable internal articles (each guaranteed to have an article body), newest first. *)
val articles : t -> (Post.metadata * Post.article) list

(** Look up a publishable internal article by slug. *)
val find_article : t -> Slug.t -> (Post.metadata * Post.article) option

(** All tags appearing on publishable posts, sorted alphabetically, each paired with its
    publishable posts sorted newest first. *)
val tags : t -> (Tag.t * Post.t list) list
