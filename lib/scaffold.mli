open! Core

(** Pure helpers for scaffolding new draft blog posts ([bitz new]). *)

(** Normalizes a human title into a clean lowercase hyphenated [Slug.t].
    Idempotent on any slug it produces. *)
val suggest_slug : string -> Slug.t Or_error.t

(** Renders a new Markdown draft post with [draft: true], [external: false], safely
    quoted YAML title, ISO publication date, and optional tags. *)
val render_draft_post : title:string -> date:Date.t -> tags:Tag.t list -> string
