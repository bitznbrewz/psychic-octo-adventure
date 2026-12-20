open! Core

(** A validated URL permalink segment (e.g. ["the_struggle"] or ["hello-world"]).

    Preserves underscores for compatibility with existing published permalinks. *)
type t [@@deriving compare, equal, sexp_of]

include Comparable.S_plain with type t := t

(** Validates that [s] is non-empty, contains only lowercase ASCII letters, digits,
    hyphens, or underscores, and neither starts nor ends with a separator. *)
val of_string : string -> t Or_error.t

val to_string : t -> string
