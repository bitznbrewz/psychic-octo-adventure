open! Core

(** Site-wide configuration loaded from [site.sexp] and validated into domain types. *)
type t [@@deriving sexp_of]

val of_sexp_string : string -> t Or_error.t
val title : t -> string
val description : t -> string
val base_url : t -> External_url.t
val author : t -> string
val github_url : t -> External_url.t option
val x_url : t -> External_url.t option
