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

let paths_overlap a b =
  is_same_or_ancestor ~ancestor:a ~path:b || is_same_or_ancestor ~ancestor:b ~path:a
;;

let strip_trailing_slashes raw =
  let stripped = String.rstrip raw ~drop:(Char.equal '/') in
  if String.is_empty stripped && not (String.is_empty raw) then "/" else stripped
;;

let canonicalize_existing path =
  Or_error.try_with (fun () -> Filename_unix.realpath path)
  |> Or_error.tag_s ~tag:[%message "failed to resolve path" (path : string)]
;;

let reject_symlink_ancestors raw_parent =
  if Filename.is_absolute raw_parent || String.equal raw_parent "."
  then Ok ()
  else (
    let parts =
      String.split raw_parent ~on:'/' |> List.filter ~f:(Fn.non String.is_empty)
    in
    let rec loop prefix = function
      | [] -> Ok ()
      | seg :: rest ->
        let next = if String.is_empty prefix then seg else Filename.concat prefix seg in
        (match Core_unix.lstat next with
         | { st_kind = S_LNK; _ } ->
           Or_error.error_s
             [%message
               "refusing to publish beneath symlink ancestor directory"
                 (raw_parent : string)
                 ~symlink:(next : string)]
         | _ -> loop next rest
         | exception _ -> loop next rest)
    in
    loop "" parts)
;;

let resolve_and_validate_destination ~output_dir ~protected_paths =
  let open Or_error.Let_syntax in
  let trimmed = String.strip output_dir in
  if String.is_empty trimmed
  then Or_error.error_string "output directory must not be empty"
  else (
    let cleaned = strip_trailing_slashes trimmed in
    let base = Filename.basename cleaned in
    if String.equal cleaned "/"
    then Or_error.error_string "refusing to publish to filesystem root '/'"
    else if String.equal base "." || String.equal base ".."
    then
      Or_error.error_s
        [%message "output directory must not end with '.' or '..'" (output_dir : string)]
    else (
      let raw_parent = Filename.dirname cleaned in
      let%bind () = reject_symlink_ancestors raw_parent in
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
      let canonical_dest =
        if String.equal canonical_parent "/"
        then "/" ^ base
        else Filename.concat canonical_parent base
      in
      if String.equal canonical_dest "/"
      then Or_error.error_string "refusing to publish to filesystem root '/'"
      else (
        let%bind canonical_cwd = canonicalize_existing (Sys_unix.getcwd ()) in
        if is_same_or_ancestor ~ancestor:canonical_dest ~path:canonical_cwd
        then
          Or_error.error_s
            [%message
              "refusing to publish to current directory or its ancestor"
                (output_dir : string)
                (canonical_dest : string)
                (canonical_cwd : string)]
        else (
          let%map () =
            List.map protected_paths ~f:(fun protected ->
              match Core_unix.lstat protected with
              | exception Core_unix.Unix_error (ENOENT, _, _) -> Ok ()
              | _ ->
                let%bind canonical_protected = canonicalize_existing protected in
                if paths_overlap canonical_dest canonical_protected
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
          canonical_parent, base, canonical_dest))))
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

let with_publish_lock ~canonical_dest ~f =
  let lock_hash = Md5.digest_string canonical_dest |> Md5.to_hex in
  let lock_path =
    Filename.concat Filename.temp_dir_name (sprintf "bitz-publish-%s.lock" lock_hash)
  in
  let fd = Core_unix.openfile lock_path ~mode:[ O_CREAT; O_RDWR ] ~perm:0o600 in
  Exn.protect
    ~f:(fun () ->
      match Core_unix.lockf fd ~mode:F_TLOCK ~len:0L with
      | () -> f ()
      | exception Core_unix.Unix_error ((EACCES | EAGAIN), _, _) ->
        Or_error.error_s
          [%message
            "another bitz publish is already running for this output directory"
              (canonical_dest : string)])
    ~finally:(fun () -> Core_unix.close fd)
;;

let publish ~output_dir ~protected_paths ~force artifacts =
  let open Or_error.Let_syntax in
  let%bind canonical_parent, base, canonical_dest =
    resolve_and_validate_destination ~output_dir ~protected_paths
  in
  with_publish_lock ~canonical_dest ~f:(fun () ->
    let%bind target_exists = check_existing_ownership ~canonical_dest ~force in
    Or_error.try_with (fun () ->
      let staging_dir =
        create_unique_sibling_dir ~parent:canonical_parent ~prefix:("bitz-staging-" ^ base)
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
                ~prefix:("bitz-backup-" ^ base)
            in
            Core_unix.rename ~src:canonical_dest ~dst:backup_dir;
            match Core_unix.rename ~src:staging_dir ~dst:canonical_dest with
            | () ->
              staging_moved := true;
              rm_rf backup_dir
            | exception exn ->
              (try Core_unix.rename ~src:backup_dir ~dst:canonical_dest with
               | _ -> ());
              raise exn)
          else (
            Core_unix.rename ~src:staging_dir ~dst:canonical_dest;
            staging_moved := true))
        ~finally:(fun () -> if not !staging_moved then rm_rf staging_dir))
    |> Or_error.tag_s
         ~tag:[%message "failed to publish static output" (canonical_dest : string)])
;;
