open! Core

(** YAML frontmatter splitting and typed field extraction. *)

module Fields : sig
  type t

  val required_string : t -> string -> string Or_error.t
  val optional_string : t -> string -> string option Or_error.t
  val required_bool : t -> string -> bool Or_error.t
  val optional_bool : t -> string -> default:bool -> bool Or_error.t
  val required_date : t -> string -> Date.t Or_error.t
  val required_url : t -> string -> External_url.t Or_error.t
  val optional_url : t -> string -> External_url.t option Or_error.t
  val optional_rel_path : t -> string -> Rel_path.t option Or_error.t
end

type split =
  { fields : Fields.t
  ; body : string
  ; body_start_line : int
  }

(** Splits a Markdown document beginning with a [---] YAML frontmatter block into parsed
    YAML fields, the Markdown body, and the 1-based line number where the body starts. *)
val parse : string -> split Or_error.t
