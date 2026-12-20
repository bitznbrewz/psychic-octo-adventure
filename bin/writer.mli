open! Core

(** Safe publication of planned [Bitz.Artifact.t] lists into a target directory.

    Safety and swap semantics:
    - Validates [output_dir] before any filesystem mutation: rejects empty paths,
      filesystem roots, [.] / [..] targets, symlinks, ancestors of the working directory,
      overlaps with [protected_paths], and existing non-empty directories lacking a
      [.bitz-output] ownership marker (unless [~force:true]).
    - Serializes concurrent publishers targeting the same canonical output directory via
      an advisory lockfile.
    - Builds into an exclusively created sibling staging directory using exclusive file
      creation ([O_EXCL]), then swaps into place via backup-and-rename with automatic
      rollback on rename failure (portable POSIX swap; there is a brief non-atomic window
      between moving the old directory to backup and renaming staging into place). *)

val marker_filename : string

val publish
  :  output_dir:string
  -> protected_paths:string list
  -> force:bool
  -> Bitz.Artifact.t list
  -> unit Or_error.t
