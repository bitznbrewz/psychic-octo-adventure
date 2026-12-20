open! Core

(** Pure helpers for scaffolding new draft blog posts ([bitz new]). *)

(** Normalizes a human title into a clean lowercase hyphenated [Slug.t].
    Idempotent on any slug it produces. *)
val suggest_slug : string -> Slug.t Or_error.t

(** Renders a new Markdown draft post with [draft: true], [external: false], safely
    YAML-escaped title and double-quoted tags, and validates that the generated document
    parses cleanly before returning. *)
val render_draft_post
  :  title:string
  -> date:Date.t
  -> tags:Tag.t list
  -> string Or_error.t
