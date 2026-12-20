open! Core

(** Parsed Markdown document backed by Cmarkit. *)
type t

(** Parses CommonMark + GitHub-flavored extensions (tables, strikethrough, task lists,
    footnotes, automatic heading IDs). *)
val of_string : string -> t

(** Renders the document to HTML in safe mode. *)
val to_html_string : t -> string
