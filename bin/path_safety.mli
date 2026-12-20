open! Core

(** Shared filesystem path & symlink validation helpers for the CLI shell. *)

val strip_trailing_slashes : string -> string

(** Rejects any symlink component along [path] (both relative and absolute, including
    trailing-slash and [/.] forms), permitting only macOS top-level OS aliases
    ([/tmp], [/var], [/etc] -> [private/*]). *)
val reject_symlink_components : label:string -> string -> unit Or_error.t

(** Returns [(st_dev, st_ino)] for an existing path via [lstat], if it exists. *)
val device_inode : string -> (int * int) option

(** Returns [(st_dev, st_ino)] for [canonical_path] and every ancestor up to [/]. *)
val ancestor_identities : string -> (int * int) list
