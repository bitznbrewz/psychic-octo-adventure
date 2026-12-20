open! Core

(** A validated lowercase topic tag (e.g. ["ai"], ["3d-printing"], ["ubiquiti"]). *)
type t [@@deriving compare, equal, sexp_of]

include Comparable.S_plain with type t := t

(** Validates that [s] is non-empty, contains only lowercase ASCII letters, digits, or
    hyphens, and neither begins nor ends with ['-'] (nor contains ["--"]). *)
val of_string : string -> t Or_error.t

val to_string : t -> string
