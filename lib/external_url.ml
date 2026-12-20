open! Core

type t = string [@@deriving compare, equal, sexp_of]

let of_string raw =
  let trimmed = String.strip raw in
  if String.is_empty trimmed
  then Or_error.error_string "URL must not be empty"
  else (
    let uri = Uri.of_string trimmed in
    match Uri.scheme uri, Uri.host uri with
    | Some ("http" | "https"), Some host when not (String.is_empty host) -> Ok trimmed
    | scheme, host ->
      Or_error.error_s
        [%message
          "URL must be an http:// or https:// URL with a non-empty host"
            (trimmed : string)
            (scheme : string option)
            (host : string option)])
;;

let to_string t = t
let to_string_no_trailing_slash t = String.rstrip t ~drop:(Char.equal '/')
