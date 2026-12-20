open! Core

(** Pure validator for internal links, image references, heading fragments, and
    [ogImagePath] assets across publishable articles. *)

val check : site:Site.t -> output_paths:Rel_path.Set.t -> Diagnostic.t list
