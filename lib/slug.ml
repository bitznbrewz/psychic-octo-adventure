open! Core

module T = struct
  type t = string [@@deriving compare, equal, sexp_of]
end

include T
include Comparable.Make_plain (T)

let is_separator = function
  | '-' | '_' -> true
  | _ -> false
;;

let is_valid_char = function
  | 'a' .. 'z' | '0' .. '9' | '-' | '_' -> true
  | _ -> false
;;

let max_length = 100

let of_string raw =
  if String.is_empty raw
  then Or_error.error_string "slug must not be empty"
  else if Int.(String.length raw > max_length)
  then
    Or_error.error_s
      [%message
        "slug exceeds maximum length" (max_length : int) ~length:(String.length raw : int)]
  else if not (String.for_all raw ~f:is_valid_char)
  then
    Or_error.error_s
      [%message
        "slug contains invalid characters (allowed: lowercase a-z, 0-9, '-', '_')"
          (raw : string)]
  else if is_separator raw.[0] || is_separator raw.[String.length raw - 1]
  then
    Or_error.error_s
      [%message "slug must not begin or end with '-' or '_'" (raw : string)]
  else Ok raw
;;

let to_string t = t
