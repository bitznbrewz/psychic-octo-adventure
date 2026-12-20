open! Core

(** Structured compiler-style diagnostics for multi-error reporting. *)

type t =
  { path : Rel_path.t option
  ; line : int option
  ; field : string option
  ; message : string
  }
[@@deriving compare, equal, sexp_of]

val create : ?path:Rel_path.t -> ?line:int -> ?field:string -> string -> t
val of_error : ?path:Rel_path.t -> ?line:int -> ?field:string -> Error.t -> t

(** Deterministic sort by source path, line number, field, then message. *)
val sort : t list -> t list

(** Renders a concise human-readable line, e.g.
    ["content/blog/post.md:4 [date]: invalid calendar date"]. *)
val format_human : t -> string

(** Converts a non-empty diagnostic list into a single formatted [Error.t]. *)
val to_error : t list -> Error.t
