open! Core

(** Atomic publication of planned [Bitz.Artifact.t] lists into a target directory. *)

val publish : output_dir:string -> Bitz.Artifact.t list -> unit Or_error.t
