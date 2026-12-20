open! Core

(** A validated external HTTP or HTTPS URL. *)
type t [@@deriving compare, equal, sexp_of]

val of_string : string -> t Or_error.t
val to_string : t -> string

(** Returns the URL without any trailing ['/'] characters, useful for joining site paths. *)
val to_string_no_trailing_slash : t -> string
