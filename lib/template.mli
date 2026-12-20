open! Core

(** Pure page templates composing [Html.t] trees from domain values. *)

val home_page : config:Config.t -> Html.t
val blog_index_page : config:Config.t -> site:Site.t -> Html.t

val article_page
  :  config:Config.t
  -> metadata:Post.metadata
  -> article:Post.article
  -> Html.t

val not_found_page : config:Config.t -> Html.t
