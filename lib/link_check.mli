open! Core

(** Pure validator for internal links, image references, heading fragments, unsafe URI
    schemes, and [ogImagePath] assets across publishable articles. *)

val check
  :  articles:(Post.metadata * Post.article) list
  -> generated_paths:Rel_path.Set.t
  -> asset_paths:Rel_path.Set.t
  -> article_headings:String.Set.t Rel_path.Map.t
  -> ignored_paths:Rel_path.Set.t
  -> Diagnostic.t list
