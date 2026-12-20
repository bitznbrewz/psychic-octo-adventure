open! Core

(** Planned output files produced by the pure build core and materialized by the CLI. *)

type t =
  | Generated of
      { path : Rel_path.t
      ; contents : string
      }
  | Copy of
      { source_path : string
      ; destination : Rel_path.t
      }
[@@deriving compare, equal, sexp_of]

val destination : t -> Rel_path.t

(** Verifies that no two artifacts target the same destination path. *)
val check_unique_destinations : t list -> unit Or_error.t
