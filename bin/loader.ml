open! Core

let read_config ~path =
  let open Or_error.Let_syntax in
  let%bind contents =
    Or_error.try_with (fun () -> In_channel.read_all path)
    |> Or_error.tag_s ~tag:[%message "failed to read config file" (path : string)]
  in
  Bitz.Config.of_sexp_string contents
;;

let list_dir_sorted dir =
  match Sys_unix.is_directory dir with
  | `No | `Unknown -> Ok []
  | `Yes ->
    Or_error.try_with (fun () -> Sys_unix.ls_dir dir |> List.sort ~compare:String.compare)
    |> Or_error.tag_s ~tag:[%message "failed to list directory" (dir : string)]
;;

let read_sources ~content_dir =
  let open Or_error.Let_syntax in
  let dir = Filename.concat content_dir "blog" in
  let%bind entries = list_dir_sorted dir in
  entries
  |> List.filter ~f:(fun name -> String.is_suffix name ~suffix:".md")
  |> List.map ~f:(fun name ->
    let full_path = Filename.concat dir name in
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
  let rec walk ~prefix_segments ~current_dir =
    let%bind entries = list_dir_sorted current_dir in
    entries
    |> List.filter ~f:(fun name -> not (String.is_prefix name ~prefix:"."))
    |> List.map ~f:(fun name ->
      let full_path = Filename.concat current_dir name in
      let next_segments = prefix_segments @ [ name ] in
      match Sys_unix.is_directory full_path with
      | `Yes -> walk ~prefix_segments:next_segments ~current_dir:full_path
      | `No ->
        let%map output_path = Bitz.Rel_path.of_segments next_segments in
        [ { Bitz.Source.Asset.source_path = full_path; output_path } ]
      | `Unknown ->
        Or_error.error_s [%message "cannot stat public asset" (full_path : string)])
    |> Or_error.combine_errors
    |> Or_error.map ~f:List.concat
  in
  walk ~prefix_segments:[] ~current_dir:public_dir
;;
