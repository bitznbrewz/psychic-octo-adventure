open! Core

(** Safe publication of planned [Bitz.Artifact.t] lists into a target directory.

    Safety and swap semantics:
    - Validates [output_dir] before any filesystem mutation: rejects empty paths,
      leading/trailing whitespace, filesystem roots, [.] / [..] targets, symlink
      components (relative or absolute), ancestors of the working directory, overlaps
      with [protected_paths] (checked by both canonical filesystem identity [(st_dev,
      st_ino)] and case-folded path), and existing non-empty directories lacking a
      [.bitz-output] ownership marker (unless [~force:true]).
    - Serializes concurrent publishers in the destination's parent directory via an
      exclusively created [.bitz-publish.lock] directory ([mkdir]), avoiding symlink
      traversal, unrelated-file deletion, [TMPDIR] mismatches, and Unicode case-folding
      lock bypasses.
    - Builds into an exclusively created sibling staging directory using exclusive file
      creation ([O_EXCL]), then swaps into place via backup-and-rename with automatic
      rollback on rename failure (portable POSIX swap; brief non-atomic window between
      moving the prior output to backup and renaming staging into place).
    - Returns any non-fatal post-publish backup cleanup warnings in [Ok warnings] so a
      live site replacement is never misreported as a publish failure. *)

val marker_filename : string

val publish
  :  output_dir:string
  -> protected_paths:string list
  -> force:bool
  -> Bitz.Artifact.t list
  -> string list Or_error.t
