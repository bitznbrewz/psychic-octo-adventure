open! Core

let marker_filename = ".bitz-output"
let marker_contents = "bitz-static-site-output\n"

let rec rm_rf path =
  match Core_unix.lstat path with
  | exception Core_unix.Unix_error (ENOENT, _, _) -> ()
  | { st_kind = S_DIR; _ } ->
    Sys_unix.ls_dir path |> List.iter ~f:(fun entry -> rm_rf (Filename.concat path entry));
    Core_unix.rmdir path
  | _ -> Core_unix.unlink path
;;

let is_same_or_ancestor ~ancestor ~path =
  String.equal ancestor path
  ||
  let prefix = if String.equal ancestor "/" then "/" else ancestor ^ "/" in
  String.is_prefix path ~prefix
;;

let paths_overlap_ci a b =
  let a = String.lowercase a in
  let b = String.lowercase b in
  is_same_or_ancestor ~ancestor:a ~path:b || is_same_or_ancestor ~ancestor:b ~path:a
;;

let canonicalize_existing path =
  Or_error.try_with (fun () -> Filename_unix.realpath path)
  |> Or_error.tag_s ~tag:[%message "failed to resolve path" (path : string)]
;;

let same_identity (d1, i1) (d2, i2) = Int.equal d1 d2 && Int.equal i1 i2

let resolve_and_validate_destination ~output_dir ~protected_paths =
  let open Or_error.Let_syntax in
  if String.is_empty output_dir
  then Or_error.error_string "output directory must not be empty"
  else if not (String.equal output_dir (String.strip output_dir))
  then
    Or_error.error_s
      [%message
        "output directory must not have leading or trailing whitespace"
          (output_dir : string)]
  else (
    let cleaned = Path_safety.strip_trailing_slashes output_dir in
    let base = Filename.basename cleaned in
    if String.equal cleaned "/"
    then Or_error.error_string "refusing to publish to filesystem root '/'"
    else if String.equal base "." || String.equal base ".."
    then
      Or_error.error_s
        [%message "output directory must not end with '.' or '..'" (output_dir : string)]
    else (
      let%bind () =
        Path_safety.reject_symlink_components ~label:"output directory" cleaned
      in
      let raw_parent = Filename.dirname cleaned in
      let%bind canonical_parent =
        match Core_unix.lstat raw_parent with
        | exception Core_unix.Unix_error (ENOENT, _, _) ->
          Or_error.error_s
            [%message
              "parent directory of output path does not exist"
                (output_dir : string)
                (raw_parent : string)]
        | exception exn ->
          Or_error.error_s
            [%message
              "failed to stat parent directory of output path"
                (raw_parent : string)
                (exn : exn)]
        | { st_kind = S_LNK; _ } ->
          Or_error.error_s
            [%message
              "refusing to publish beneath symlink parent directory"
                (output_dir : string)
                (raw_parent : string)]
        | { st_kind = S_DIR; _ } -> canonicalize_existing raw_parent
        | { st_kind; _ } ->
          Or_error.error_s
            [%message
              "parent of output path is not a directory"
                (raw_parent : string)
                (st_kind : Core_unix.file_kind)]
      in
      let candidate_dest =
        if String.equal canonical_parent "/"
        then "/" ^ base
        else Filename.concat canonical_parent base
      in
      (* If the target already exists as a real directory, resolve its exact on-disk
         canonical path so case-insensitive filesystems cannot disguise protected paths. *)
      let%bind canonical_dest, dest_identity_opt =
        match Core_unix.lstat candidate_dest with
        | exception Core_unix.Unix_error (ENOENT, _, _) -> Ok (candidate_dest, None)
        | exception exn ->
          Or_error.error_s
            [%message
              "failed to stat output directory" (candidate_dest : string) (exn : exn)]
        | { st_kind = S_LNK; _ } ->
          Or_error.error_s
            [%message
              "refusing to replace symlink at output path" (candidate_dest : string)]
        | { st_kind = S_DIR; st_dev; st_ino; _ } ->
          let%map real = canonicalize_existing candidate_dest in
          real, Some (st_dev, st_ino)
        | { st_kind; _ } ->
          Or_error.error_s
            [%message
              "refusing to overwrite non-directory at output path"
                (candidate_dest : string)
                (st_kind : Core_unix.file_kind)]
      in
      let canonical_base = Filename.basename canonical_dest in
      if String.equal canonical_dest "/"
      then Or_error.error_string "refusing to publish to filesystem root '/'"
      else (
        let%bind canonical_cwd = canonicalize_existing (Sys_unix.getcwd ()) in
        let cwd_ancestors = Path_safety.ancestor_identities canonical_cwd in
        let dest_is_cwd_or_ancestor =
          is_same_or_ancestor
            ~ancestor:(String.lowercase canonical_dest)
            ~path:(String.lowercase canonical_cwd)
          ||
          match dest_identity_opt with
          | None -> false
          | Some id -> List.exists cwd_ancestors ~f:(same_identity id)
        in
        if dest_is_cwd_or_ancestor
        then
          Or_error.error_s
            [%message
              "refusing to publish to current directory or its ancestor"
                (output_dir : string)
                (canonical_dest : string)
                (canonical_cwd : string)]
        else (
          let parent_ancestors = Path_safety.ancestor_identities canonical_parent in
          let dest_self_and_ancestors =
            match dest_identity_opt with
            | Some id -> id :: parent_ancestors
            | None -> parent_ancestors
          in
          let%map () =
            List.map protected_paths ~f:(fun protected ->
              let cleaned_prot = Path_safety.strip_trailing_slashes protected in
              match Core_unix.lstat cleaned_prot with
              | exception Core_unix.Unix_error (ENOENT, _, _) -> Ok ()
              | _ ->
                let%bind canonical_protected = canonicalize_existing cleaned_prot in
                let prot_ancestors =
                  Path_safety.ancestor_identities canonical_protected
                in
                let prot_id_opt = Path_safety.device_inode canonical_protected in
                let overlaps_by_id =
                  (match dest_identity_opt with
                   | Some dest_id -> List.exists prot_ancestors ~f:(same_identity dest_id)
                   | None -> false)
                  ||
                  match prot_id_opt with
                  | Some prot_id ->
                    List.exists dest_self_and_ancestors ~f:(same_identity prot_id)
                  | None -> false
                in
                let overlaps_by_path =
                  paths_overlap_ci canonical_dest canonical_protected
                in
                if overlaps_by_id || overlaps_by_path
                then
                  Or_error.error_s
                    [%message
                      "refusing to publish to path overlapping protected input"
                        (output_dir : string)
                        (canonical_dest : string)
                        (protected : string)]
                else Ok ())
            |> Or_error.combine_errors_unit
          in
          canonical_parent, canonical_base, canonical_dest))))
;;

let check_existing_ownership ~canonical_dest ~force =
  match Core_unix.lstat canonical_dest with
  | exception Core_unix.Unix_error (ENOENT, _, _) -> Ok false
  | exception exn ->
    Or_error.error_s
      [%message "failed to stat output directory" (canonical_dest : string) (exn : exn)]
  | { st_kind = S_LNK; _ } ->
    Or_error.error_s
      [%message "refusing to replace symlink at output path" (canonical_dest : string)]
  | { st_kind = S_DIR; _ } ->
    let entries = Sys_unix.ls_dir canonical_dest in
    if List.is_empty entries || force
    then Ok true
    else (
      let marker = Filename.concat canonical_dest marker_filename in
      match Core_unix.lstat marker with
      | { st_kind = S_REG; _ } -> Ok true
      | _ | (exception Core_unix.Unix_error (ENOENT, _, _)) ->
        Or_error.error_s
          [%message
            "refusing to overwrite existing non-empty directory not created by bitz \
             (pass -force to replace)"
              (canonical_dest : string)])
  | { st_kind; _ } ->
    Or_error.error_s
      [%message
        "refusing to overwrite non-directory at output path"
          (canonical_dest : string)
          (st_kind : Core_unix.file_kind)]
;;

let write_file_exclusive ~path ~data =
  let fd = Core_unix.openfile path ~mode:[ O_WRONLY; O_CREAT; O_EXCL ] ~perm:0o644 in
  Exn.protect
    ~f:(fun () ->
      let oc = Core_unix.out_channel_of_descr fd in
      Out_channel.output_string oc data;
      Out_channel.flush oc)
    ~finally:(fun () -> Core_unix.close fd)
;;

let write_artifact ~root (artifact : Bitz.Artifact.t) =
  let rel = Bitz.Artifact.destination artifact |> Bitz.Rel_path.to_string in
  let full_dest = Filename.concat root rel in
  let parent = Filename.dirname full_dest in
  Core_unix.mkdir_p parent;
  let data =
    match artifact with
    | Bitz.Artifact.Generated { contents; _ } -> contents
    | Bitz.Artifact.Copy { source_path; _ } -> In_channel.read_all source_path
  in
  write_file_exclusive ~path:full_dest ~data
;;

let create_unique_sibling_dir ~parent ~prefix =
  let pid = Core_unix.getpid () |> Pid.to_int in
  let rec attempt n =
    if n > 64
    then failwith "failed to allocate unique sibling staging directory"
    else (
      let nonce = Random.State.int (Random.State.make_self_init ()) 1_000_000 in
      let candidate = Filename.concat parent (sprintf ".%s.%d.%d" prefix pid nonce) in
      match Core_unix.mkdir candidate ~perm:0o755 with
      | () -> candidate
      | exception Core_unix.Unix_error (EEXIST, _, _) -> attempt (n + 1))
  in
  attempt 0
;;

let pick_unused_sibling_path ~parent ~prefix =
  let pid = Core_unix.getpid () |> Pid.to_int in
  let rec attempt n =
    if n > 64
    then failwith "failed to allocate unique sibling backup path"
    else (
      let nonce = Random.State.int (Random.State.make_self_init ()) 1_000_000 in
      let candidate = Filename.concat parent (sprintf ".%s.%d.%d" prefix pid nonce) in
      match Core_unix.lstat candidate with
      | exception Core_unix.Unix_error (ENOENT, _, _) -> candidate
      | _ -> attempt (n + 1))
  in
  attempt 0
;;

(* Stable parent-directory lockfile independent of TMPDIR and destination casing.
   Uses lockf + inode verification so concurrent publishers collide reliably, crashes
   auto-release via kernel lock cleanup, and normal completion leaves no stray file. *)
let with_publish_lock ~canonical_parent ~canonical_base ~canonical_dest ~f =
  let key = Md5.digest_string (String.lowercase canonical_base) |> Md5.to_hex in
  let lock_path = Filename.concat canonical_parent (sprintf ".bitz-lock.%s" key) in
  let rec acquire attempts =
    if attempts > 8
    then
      Or_error.error_s
        [%message
          "another bitz publish is already running for this output directory"
            (canonical_dest : string)]
    else (
      let fd = Core_unix.openfile lock_path ~mode:[ O_CREAT; O_RDWR ] ~perm:0o600 in
      let closed = ref false in
      let close_once () =
        if not !closed
        then (
          closed := true;
          Core_unix.close fd)
      in
      match Core_unix.lockf fd ~mode:F_TLOCK ~len:0L with
      | exception Core_unix.Unix_error ((EACCES | EAGAIN), _, _) ->
        close_once ();
        Or_error.error_s
          [%message
            "another bitz publish is already running for this output directory"
              (canonical_dest : string)]
      | exception exn ->
        close_once ();
        Or_error.error_s
          [%message "failed to acquire publish lock" (lock_path : string) (exn : exn)]
      | () ->
        let fd_stat = Core_unix.fstat fd in
        let path_matches =
          match Core_unix.lstat lock_path with
          | st -> Int.equal st.st_dev fd_stat.st_dev && Int.equal st.st_ino fd_stat.st_ino
          | exception _ -> false
        in
        if not path_matches
        then (
          close_once ();
          acquire (attempts + 1))
        else
          Exn.protect ~f ~finally:(fun () ->
            (match Core_unix.lstat lock_path with
             | st
               when Int.equal st.st_dev fd_stat.st_dev
                    && Int.equal st.st_ino fd_stat.st_ino ->
               (try Core_unix.unlink lock_path with
                | _ -> ())
             | _ | (exception _) -> ());
            close_once ()))
  in
  acquire 0
;;

let publish ~output_dir ~protected_paths ~force artifacts =
  let open Or_error.Let_syntax in
  let%bind canonical_parent, canonical_base, canonical_dest =
    resolve_and_validate_destination ~output_dir ~protected_paths
  in
  with_publish_lock ~canonical_parent ~canonical_base ~canonical_dest ~f:(fun () ->
    let%bind target_exists = check_existing_ownership ~canonical_dest ~force in
    let warnings = ref [] in
    let%map () =
      Or_error.try_with_join (fun () ->
        let staging_dir =
          create_unique_sibling_dir
            ~parent:canonical_parent
            ~prefix:("bitz-staging-" ^ canonical_base)
        in
        let staging_moved = ref false in
        Exn.protect
          ~f:(fun () ->
            List.iter artifacts ~f:(write_artifact ~root:staging_dir);
            write_file_exclusive
              ~path:(Filename.concat staging_dir marker_filename)
              ~data:marker_contents;
            if target_exists
            then (
              let backup_dir =
                pick_unused_sibling_path
                  ~parent:canonical_parent
                  ~prefix:("bitz-backup-" ^ canonical_base)
              in
              Core_unix.rename ~src:canonical_dest ~dst:backup_dir;
              match Core_unix.rename ~src:staging_dir ~dst:canonical_dest with
              | () ->
                staging_moved := true;
                (try rm_rf backup_dir with
                 | exn ->
                   warnings
                   := sprintf
                        "published site successfully, but failed to clean up backup \
                         directory %s: %s"
                        backup_dir
                        (Exn.to_string exn)
                      :: !warnings);
                Ok ()
              | exception publish_exn ->
                (match Core_unix.rename ~src:backup_dir ~dst:canonical_dest with
                 | () ->
                   Or_error.error_s
                     [%message
                       "failed to swap staged output into place (previous site restored)"
                         (canonical_dest : string)
                         (publish_exn : exn)]
                 | exception rollback_exn ->
                   Or_error.error_s
                     [%message
                       "CRITICAL: failed to swap staged output AND failed to restore \
                        previous site from backup"
                         (canonical_dest : string)
                         (backup_dir : string)
                         (publish_exn : exn)
                         (rollback_exn : exn)]))
            else (
              Core_unix.rename ~src:staging_dir ~dst:canonical_dest;
              staging_moved := true;
              Ok ()))
          ~finally:(fun () ->
            if not !staging_moved
            then (
              try rm_rf staging_dir with
              | _ -> ())))
      |> Or_error.tag_s
           ~tag:[%message "failed to publish static output" (canonical_dest : string)]
    in
    List.rev !warnings)
;;
