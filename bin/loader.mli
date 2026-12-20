open! Core

(** Imperative input discovery for [site.sexp], [content/], and [public/]. *)

val read_config : path:string -> Bitz.Config.t Or_error.t
val read_sources : content_dir:string -> Bitz.Source.t list Or_error.t
val read_assets : public_dir:string -> Bitz.Source.Asset.t list Or_error.t
