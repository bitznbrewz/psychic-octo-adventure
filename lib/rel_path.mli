open! Core

(** A safe, normalized POSIX-style relative path beneath the output root.

    Invariants:
    - Never empty
    - Never absolute (no leading ['/'])
    - Contains no ['\\'], ["."], [".."], or empty path segments *)
type t [@@deriving compare, equal, sexp_of]

include Comparable.S_plain with type t := t

val of_string : string -> t Or_error.t
val of_segments : string list -> t Or_error.t
val to_string : t -> string
val segments : t -> string list
