open! Core

let rec rm_rf path =
  match Core_unix.lstat path with
  | exception Core_unix.Unix_error (ENOENT, _, _) -> ()
  | { st_kind = S_DIR; _ } ->
    Sys_unix.ls_dir path |> List.iter ~f:(fun entry -> rm_rf (Filename.concat path entry));
    Core_unix.rmdir path
  | _ -> Core_unix.unlink path
;;

let write_artifact ~root (artifact : Bitz.Artifact.t) =
  let rel = Bitz.Artifact.destination artifact |> Bitz.Rel_path.to_string in
  let full_dest = Filename.concat root rel in
  let parent = Filename.dirname full_dest in
  Core_unix.mkdir_p parent;
  match artifact with
  | Bitz.Artifact.Generated { contents; _ } ->
    Out_channel.write_all full_dest ~data:contents
  | Bitz.Artifact.Copy { source_path; _ } ->
    let data = In_channel.read_all source_path in
    Out_channel.write_all full_dest ~data
;;

let publish ~output_dir artifacts =
  let clean_output = String.rstrip output_dir ~drop:(Char.equal '/') in
  let output_dir = if String.is_empty clean_output then "pages" else clean_output in
  let pid = Core_unix.getpid () |> Pid.to_int in
  let staging_dir = sprintf "%s.staging.%d" output_dir pid in
  Or_error.try_with (fun () ->
    rm_rf staging_dir;
    Core_unix.mkdir_p staging_dir;
    Exn.protect
      ~f:(fun () ->
        List.iter artifacts ~f:(write_artifact ~root:staging_dir);
        rm_rf output_dir;
        Core_unix.rename ~src:staging_dir ~dst:output_dir)
      ~finally:(fun () ->
        if Poly.equal (Sys_unix.file_exists staging_dir) `Yes then rm_rf staging_dir))
  |> Or_error.tag_s
       ~tag:[%message "failed to publish static output" (output_dir : string)]
;;
