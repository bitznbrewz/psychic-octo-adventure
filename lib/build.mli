open! Core

(** Pure, deterministic build planner transforming inputs into output artifacts. *)

type summary =
  { published_posts : int
  ; article_pages : int
  ; generated_files : int
  ; copied_assets : int
  }
[@@deriving sexp_of]

type plan =
  { artifacts : Artifact.t list
  ; summary : summary
  }

(** Validates all inputs, enforces site invariants, and produces a deterministically
    ordered list of output artifacts. Performs no filesystem or clock I/O. *)
val plan
  :  ?include_drafts:bool
  -> config:Config.t
  -> sources:Source.t list
  -> assets:Source.Asset.t list
  -> unit
  -> plan Or_error.t
