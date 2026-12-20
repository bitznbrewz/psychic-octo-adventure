open! Core

let strip_trailing_slashes raw =
  let stripped = String.rstrip raw ~drop:(Char.equal '/') in
  if String.is_empty stripped && not (String.is_empty raw) then "/" else stripped
;;

let is_darwin_root_alias path =
  match path with
  | "/tmp" | "/var" | "/etc" ->
    (match Core_unix.readlink path with
     | "private/tmp" | "private/var" | "private/etc" -> true
     | _ | (exception _) -> false)
  | _ -> false
;;

let reject_symlink_components ~label raw =
  if String.is_empty raw
  then Or_error.error_s [%message "path must not be empty" (label : string)]
  else (
    let cleaned = strip_trailing_slashes raw in
    if String.equal cleaned "/"
    then Ok ()
    else (
      let is_abs = Char.equal cleaned.[0] '/' in
      let segments =
        String.split cleaned ~on:'/' |> List.filter ~f:(Fn.non String.is_empty)
      in
      let rec walk prefix = function
        | [] -> Ok ()
        | seg :: rest ->
          let next =
            if String.is_empty prefix
            then if is_abs then "/" ^ seg else seg
            else if String.equal prefix "/"
            then "/" ^ seg
            else Filename.concat prefix seg
          in
          if String.equal seg "." || String.equal seg ".."
          then walk next rest
          else (
            match Core_unix.lstat next with
            | exception Core_unix.Unix_error (ENOENT, _, _) -> Ok ()
            | exception exn ->
              Or_error.error_s
                [%message
                  "failed to stat path component"
                    (label : string)
                    (raw : string)
                    ~component:(next : string)
                    (exn : exn)]
            | { st_kind = S_LNK; _ } when is_darwin_root_alias next -> walk next rest
            | { st_kind = S_LNK; _ } ->
              Or_error.error_s
                [%message
                  "refusing to traverse symlink component"
                    (label : string)
                    (raw : string)
                    ~symlink:(next : string)]
            | _ -> walk next rest)
      in
      walk "" segments))
;;

let device_inode path =
  match Core_unix.lstat path with
  | stats -> Some (stats.st_dev, stats.st_ino)
  | exception _ -> None
;;

let ancestor_identities canonical_path =
  let rec loop acc cur =
    let acc =
      match device_inode cur with
      | Some id -> id :: acc
      | None -> acc
    in
    let parent = Filename.dirname cur in
    if String.equal parent cur then List.rev acc else loop acc parent
  in
  loop [] canonical_path
;;
