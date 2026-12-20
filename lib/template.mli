open! Core

(** Pure page templates composing [Html.t] trees from domain values. *)

(** Static assets referenced by templates that must be present in [public/]. *)
val required_assets : Rel_path.t list

val home_page : config:Config.t -> Html.t
val blog_index_page : config:Config.t -> site:Site.t -> Html.t

val article_page
  :  config:Config.t
  -> metadata:Post.metadata
  -> article:Post.article
  -> Html.t

val tags_index_page : config:Config.t -> site:Site.t -> Html.t
val tag_page : config:Config.t -> tag:Tag.t -> posts:Post.t list -> Html.t
val not_found_page : config:Config.t -> Html.t
