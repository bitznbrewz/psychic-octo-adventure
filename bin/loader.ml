open! Core

let lstat_kind path =
  match Core_unix.lstat path with
  | stats -> Ok stats.st_kind
  | exception Core_unix.Unix_error (ENOENT, _, _) ->
    Or_error.error_s [%message "path does not exist" (path : string)]
  | exception exn ->
    Or_error.error_s [%message "failed to stat path" (path : string) (exn : exn)]
;;

let ensure_regular_file ~label path =
  let open Or_error.Let_syntax in
  let%bind () = Path_safety.reject_symlink_components ~label path in
  let cleaned = Path_safety.strip_trailing_slashes path in
  match%bind lstat_kind cleaned with
  | S_REG -> Ok ()
  | S_LNK ->
    Or_error.error_s
      [%message "refusing to follow symlink" (label : string) (path : string)]
  | other ->
    Or_error.error_s
      [%message
        "expected regular file"
          (label : string)
          (path : string)
          ~kind:(other : Core_unix.file_kind)]
;;

let ensure_real_directory ~label path =
  let open Or_error.Let_syntax in
  let%bind () = Path_safety.reject_symlink_components ~label path in
  let cleaned = Path_safety.strip_trailing_slashes path in
  match%bind lstat_kind cleaned with
  | S_DIR -> Ok ()
  | S_LNK ->
    Or_error.error_s
      [%message "refusing to follow symlink directory" (label : string) (path : string)]
  | other ->
    Or_error.error_s
      [%message
        "expected directory"
          (label : string)
          (path : string)
          ~kind:(other : Core_unix.file_kind)]
;;

let read_config ~path =
  let open Or_error.Let_syntax in
  let%bind () = ensure_regular_file ~label:"config" path in
  let cleaned = Path_safety.strip_trailing_slashes path in
  let%bind contents =
    Or_error.try_with (fun () -> In_channel.read_all cleaned)
    |> Or_error.tag_s ~tag:[%message "failed to read config file" (path : string)]
  in
  Bitz.Config.of_sexp_string contents
;;

let list_dir_sorted ~label dir =
  let open Or_error.Let_syntax in
  let%bind () = ensure_real_directory ~label dir in
  let cleaned = Path_safety.strip_trailing_slashes dir in
  Or_error.try_with (fun () ->
    Sys_unix.ls_dir cleaned |> List.sort ~compare:String.compare)
  |> Or_error.tag_s
       ~tag:[%message "failed to list directory" (label : string) (dir : string)]
;;

let read_sources ~content_dir =
  let open Or_error.Let_syntax in
  let%bind () = ensure_real_directory ~label:"content directory" content_dir in
  let dir = Filename.concat (Path_safety.strip_trailing_slashes content_dir) "blog" in
  let%bind entries = list_dir_sorted ~label:"blog content directory" dir in
  entries
  |> List.filter ~f:(fun name -> String.is_suffix name ~suffix:".md")
  |> List.map ~f:(fun name ->
    let full_path = Filename.concat dir name in
    let%bind () = ensure_regular_file ~label:"blog post" full_path in
    let%bind rel_path = Bitz.Rel_path.of_segments [ "content"; "blog"; name ] in
    let%map contents =
      Or_error.try_with (fun () -> In_channel.read_all full_path)
      |> Or_error.tag_s
           ~tag:[%message "failed to read markdown source" (full_path : string)]
    in
    let slug_raw = String.chop_suffix_exn name ~suffix:".md" in
    { Bitz.Source.path = rel_path; slug_raw; contents })
  |> Or_error.combine_errors
;;

let read_assets ~public_dir =
  let open Or_error.Let_syntax in
  let cleaned_root = Path_safety.strip_trailing_slashes public_dir in
  let%bind () = ensure_real_directory ~label:"public directory" public_dir in
  let rec walk ~prefix_segments ~current_dir =
    let%bind entries =
      Or_error.try_with (fun () ->
        Sys_unix.ls_dir current_dir |> List.sort ~compare:String.compare)
      |> Or_error.tag_s
           ~tag:[%message "failed to list public directory" (current_dir : string)]
    in
    entries
    |> List.filter ~f:(fun name -> not (String.is_prefix name ~prefix:"."))
    |> List.map ~f:(fun name ->
      let full_path = Filename.concat current_dir name in
      let next_segments = prefix_segments @ [ name ] in
      match%bind lstat_kind full_path with
      | S_DIR -> walk ~prefix_segments:next_segments ~current_dir:full_path
      | S_REG ->
        let%map output_path = Bitz.Rel_path.of_segments next_segments in
        [ { Bitz.Source.Asset.source_path = full_path; output_path } ]
      | S_LNK ->
        Or_error.error_s
          [%message "refusing to follow symlink in public directory" (full_path : string)]
      | other ->
        Or_error.error_s
          [%message
            "unsupported non-regular file in public directory"
              (full_path : string)
              ~kind:(other : Core_unix.file_kind)])
    |> Or_error.combine_errors
    |> Or_error.map ~f:List.concat
  in
  walk ~prefix_segments:[] ~current_dir:cleaned_root
;;
