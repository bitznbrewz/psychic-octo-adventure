open! Core

module T = struct
  type t = string [@@deriving compare, equal, sexp_of]
end

include T
include Comparable.Make_plain (T)

let validate_segment segment =
  if String.is_empty segment
  then Or_error.error_string "relative path contains an empty segment"
  else if String.equal segment "." || String.equal segment ".."
  then
    Or_error.error_s
      [%message "relative path must not contain traversal segment" (segment : string)]
  else if
    String.exists segment ~f:(fun c ->
      Char.equal c '/' || Char.equal c '\\' || Char.equal c '\000')
  then
    Or_error.error_s
      [%message "relative path segment contains illegal character" (segment : string)]
  else Ok segment
;;

let of_segments segments =
  if List.is_empty segments
  then Or_error.error_string "relative path must have at least one segment"
  else
    let open Or_error.Let_syntax in
    let%map validated =
      List.map segments ~f:validate_segment |> Or_error.combine_errors
    in
    String.concat validated ~sep:"/"
;;

let of_string raw =
  if String.is_empty raw
  then Or_error.error_string "relative path must not be empty"
  else if Char.equal raw.[0] '/'
  then Or_error.error_s [%message "relative path must not be absolute" (raw : string)]
  else if String.mem raw '\\'
  then
    Or_error.error_s
      [%message "relative path must not contain backslashes" (raw : string)]
  else raw |> String.split ~on:'/' |> of_segments
;;

let to_string t = t
let segments t = String.split t ~on:'/'
