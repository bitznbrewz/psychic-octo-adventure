open! Core

(** Pure, deterministic build planner transforming inputs into output artifacts. *)

type summary =
  { published_posts : int
  ; article_pages : int
  ; tag_pages : int
  ; generated_files : int
  ; copied_assets : int
  }
[@@deriving sexp_of]

type plan =
  { artifacts : Artifact.t list
  ; summary : summary
  }

(** Validates all inputs using partial-success error accumulation so frontmatter errors,
    slug collisions, missing assets, and broken internal links/fragments across all files
    are reported together in a single run. Performs no filesystem or clock I/O. *)
val plan_with_diagnostics
  :  ?include_drafts:bool
  -> config:Config.t
  -> sources:Source.t list
  -> assets:Source.Asset.t list
  -> unit
  -> (plan, Diagnostic.t list) Result.t

(** Convenience wrapper formatting all diagnostics into a single [Or_error.t]. *)
val plan
  :  ?include_drafts:bool
  -> config:Config.t
  -> sources:Source.t list
  -> assets:Source.Asset.t list
  -> unit
  -> plan Or_error.t
