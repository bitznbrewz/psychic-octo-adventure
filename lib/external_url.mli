open! Core

(** A validated external HTTP or HTTPS URL. *)
type t [@@deriving compare, equal, sexp_of]

(** Validates an [http://] or [https://] URL with a well-formed authority (no whitespace,
    control characters, credentials, invalid host, or out-of-range port). *)
val of_string : string -> t Or_error.t

(** Validates a site base origin ([http://host[:port]] or [https://host[:port]], optional
    trailing slash only — no path prefix, query, fragment, or credentials). *)
val of_origin_string : string -> t Or_error.t

val to_string : t -> string

(** Returns the URL without any trailing ['/'] characters. *)
val to_string_no_trailing_slash : t -> string

(** Converts to a parsed [Uri.t] for structured URL assembly. *)
val to_uri : t -> Uri.t
