open! Core

type t =
  { path : Rel_path.t option
  ; line : int option
  ; field : string option
  ; message : string
  }
[@@deriving compare, equal, sexp_of]

let create ?path ?line ?field message = { path; line; field; message }

let of_error ?path ?line ?field err =
  { path; line; field; message = Error.to_string_hum err }
;;

let sort ts = List.sort ts ~compare

let format_human { path; line; field; message } =
  let location =
    match path, line with
    | Some p, Some l -> sprintf "%s:%d" (Rel_path.to_string p) l
    | Some p, None -> Rel_path.to_string p
    | None, Some l -> sprintf "<input>:%d" l
    | None, None -> "<site>"
  in
  match field with
  | Some f -> sprintf "%s [%s]: %s" location f message
  | None -> sprintf "%s: %s" location message
;;

let to_error ts =
  let formatted = sort ts |> List.map ~f:format_human |> String.concat ~sep:"\n" in
  Error.of_string formatted
;;
