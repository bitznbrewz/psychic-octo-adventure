open! Core

(** Parsed, analyzed, and pre-rendered Markdown document backed by Cmarkit.

    Performs a single pass over rendered blocks (main document, nested callouts, and
    referenced footnotes) so [heading_ids] is guaranteed to match the exact [id="..."]
    attributes emitted in [to_html_string]. *)

type link_ref =
  { target : string
  ; line : int
  ; is_image : bool
  }
[@@deriving compare, equal, sexp_of]

type t

(** Analyzes and renders Markdown, always returning the analyzed document alongside any
    custom-block diagnostics so downstream link checking can still run on valid links. *)
val analyze : ?path:Rel_path.t -> body_start_line:int -> string -> t * Diagnostic.t list

(** Convenience parser returning [Error] if any custom-block diagnostics were found. *)
val parse
  :  ?path:Rel_path.t
  -> body_start_line:int
  -> string
  -> (t, Diagnostic.t list) Result.t

(** Convenience parser returning [Or_error.t]. *)
val of_string : string -> t Or_error.t

(** Exact set of heading IDs rendered in this document. *)
val heading_ids : t -> String.Set.t

(** Exact set of all DOM anchor IDs rendered in this document (headings plus footnote and
    footnote-backlink IDs, for [#fragment] validation). *)
val anchor_ids : t -> String.Set.t

(** All link, image, and non-email autolink targets extracted from rendered blocks. *)
val links : t -> link_ref list

(** Returns the pre-rendered safe HTML with syntax highlighting and custom blocks. *)
val to_html_string : t -> string
