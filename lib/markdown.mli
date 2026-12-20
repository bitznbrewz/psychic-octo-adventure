open! Core

(** Parsed, analyzed Markdown document backed by Cmarkit.

    Parses once to extract deduplicated heading identifiers, internal link/image
    references with translated source line numbers, validated custom fenced blocks
    ([print-spec], [vlan-table], [callout]), and highlighted code blocks. *)

type link_ref =
  { target : string
  ; line : int
  ; is_image : bool
  }
[@@deriving compare, equal, sexp_of]

type t

(** Parses Markdown with CommonMark + GFM extensions, deduplicates heading IDs, extracts
    link/image references, and validates custom fenced blocks. *)
val parse
  :  ?path:Rel_path.t
  -> body_start_line:int
  -> string
  -> (t, Diagnostic.t list) Result.t

(** Convenience parser returning [Or_error.t]. *)
val of_string : string -> t Or_error.t

(** All unique heading IDs rendered in this document (for [#fragment] validation). *)
val heading_ids : t -> String.Set.t

(** All link and image targets extracted from this document, in source order. *)
val links : t -> link_ref list

(** Renders the document to safe HTML with syntax highlighting and custom blocks. *)
val to_html_string : t -> string
