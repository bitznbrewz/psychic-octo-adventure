open! Core

(** Pure representations of repository inputs passed into the build planner. *)

type t =
  { path : Rel_path.t
  ; slug_raw : string
  ; contents : string
  }
[@@deriving sexp_of]

module Asset : sig
  type t =
    { source_path : string
    ; output_path : Rel_path.t
    }
  [@@deriving compare, equal, sexp_of]
end
