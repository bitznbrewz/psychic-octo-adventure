open! Core

module T = struct
  type t = string [@@deriving compare, equal, sexp_of]
end

include T
include Comparable.Make_plain (T)

let is_valid_char = function
  | 'a' .. 'z' | '0' .. '9' | '-' -> true
  | _ -> false
;;

let max_length = 100

let of_string raw =
  let trimmed = String.strip raw in
  if String.is_empty trimmed
  then Or_error.error_string "tag must not be empty"
  else if Int.(String.length trimmed > max_length)
  then
    Or_error.error_s
      [%message
        "tag exceeds maximum length"
          (max_length : int)
          ~length:(String.length trimmed : int)]
  else if not (String.for_all trimmed ~f:is_valid_char)
  then
    Or_error.error_s
      [%message
        "tag contains invalid characters (allowed: lowercase a-z, 0-9, '-')"
          (trimmed : string)]
  else if Char.equal trimmed.[0] '-' || Char.equal trimmed.[String.length trimmed - 1] '-'
  then Or_error.error_s [%message "tag must not begin or end with '-'" (trimmed : string)]
  else if String.is_substring trimmed ~substring:"--"
  then
    Or_error.error_s
      [%message "tag must not contain consecutive hyphens" (trimmed : string)]
  else Ok trimmed
;;

let to_string t = t
