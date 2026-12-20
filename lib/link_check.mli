open! Core

(** Pure validator for internal links, same-origin absolute URLs, image references,
    anchor fragments, unsafe/malformed URI schemes, and [ogImagePath] assets across
    publishable articles. *)

val check
  :  base_url:External_url.t
  -> articles:Post.checkable_article list
  -> generated_paths:Rel_path.Set.t
  -> asset_paths:Rel_path.Set.t
  -> page_anchors:String.Set.t Rel_path.Map.t
  -> article_base_anchors:String.Set.t
  -> ignored_paths:Rel_path.Set.t
  -> Diagnostic.t list
