open! Core

(** Small, safe HTML5 combinator library.

    Invariants:
    - All text and attribute values are HTML-escaped.
    - Element names are fixed by this module.
    - Links take validated [Route.t] destinations.
    - Raw HTML insertion is restricted to trusted [Markdown.t] values and small
      theme-bootstrap scripts. *)

type t
type attr

val attr : string -> string -> attr
val class_ : string -> attr
val id : string -> attr
val lang : string -> attr
val charset : string -> attr
val name : string -> attr
val content : string -> attr
val property : string -> attr
val rel : string -> attr
val type_ : string -> attr
val target_blank : attr list
val aria_label : string -> attr
val datetime : string -> attr
val defer : attr
val text : string -> t
val empty : t
val fragment : t list -> t

(** Controlled boundary for trusted HTML produced by Cmarkit's safe Markdown renderer. *)
val of_markdown : Markdown.t -> t

val html : ?attrs:attr list -> t list -> t
val head : ?attrs:attr list -> t list -> t
val body : ?attrs:attr list -> t list -> t
val title : string -> t
val meta : attr list -> t
val link : href:Route.t -> attr list -> t
val link_canonical : url:string -> t
val script_src : src:Route.t -> ?attrs:attr list -> unit -> t
val script_inline : string -> t
val header : ?attrs:attr list -> t list -> t
val nav : ?attrs:attr list -> t list -> t
val main : ?attrs:attr list -> t list -> t
val footer : ?attrs:attr list -> t list -> t
val section : ?attrs:attr list -> t list -> t
val article : ?attrs:attr list -> t list -> t
val div : ?attrs:attr list -> t list -> t
val h1 : ?attrs:attr list -> t list -> t
val h2 : ?attrs:attr list -> t list -> t
val h3 : ?attrs:attr list -> t list -> t
val p : ?attrs:attr list -> t list -> t
val ul : ?attrs:attr list -> t list -> t
val li : ?attrs:attr list -> t list -> t
val span : ?attrs:attr list -> t list -> t
val time : datetime:string -> ?attrs:attr list -> t list -> t
val button : ?attrs:attr list -> t list -> t
val canvas : ?attrs:attr list -> t list -> t
val a : href:Route.t -> ?attrs:attr list -> t list -> t

(** Renders a node or fragment without a doctype declaration. *)
val render : t -> string

(** Renders a complete HTML5 document prefixed with [<!DOCTYPE html>]. *)
val render_document : t -> string
