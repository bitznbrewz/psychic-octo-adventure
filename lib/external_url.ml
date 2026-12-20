open! Core

type t = string [@@deriving compare, equal, sexp_of]

let has_forbidden_chars s =
  String.exists s ~f:(fun c ->
    let code = Char.to_int c in
    code <= 0x20 || code = 0x7F)
;;

let is_valid_ipv4_octet s =
  let len = String.length s in
  len >= 1
  && len <= 3
  && String.for_all s ~f:Char.is_digit
  && (len = 1 || not (Char.equal s.[0] '0'))
  &&
  match Int.of_string_opt s with
  | Some n -> n >= 0 && n <= 255
  | None -> false
;;

let is_valid_ipv4 s =
  match String.split s ~on:'.' with
  | [ a; b; c; d ] ->
    is_valid_ipv4_octet a
    && is_valid_ipv4_octet b
    && is_valid_ipv4_octet c
    && is_valid_ipv4_octet d
  | _ -> false
;;

let is_valid_ipv6_group s =
  let len = String.length s in
  len >= 1 && len <= 4 && String.for_all s ~f:Char.is_hex_digit
;;

let count_ipv6_side ~allow_trailing_ipv4 side =
  if String.is_empty side
  then Some 0
  else (
    let parts = String.split side ~on:':' in
    match List.rev parts with
    | [] -> None
    | last :: rev_init when allow_trailing_ipv4 && String.mem last '.' ->
      if is_valid_ipv4 last && List.for_all rev_init ~f:is_valid_ipv6_group
      then Some (List.length rev_init + 2)
      else None
    | _ ->
      if List.for_all parts ~f:is_valid_ipv6_group then Some (List.length parts) else None)
;;

let is_valid_ipv6 host =
  let len = String.length host in
  if len < 4 || (not (Char.equal host.[0] '[')) || not (Char.equal host.[len - 1] ']')
  then false
  else (
    let inner = String.sub host ~pos:1 ~len:(len - 2) in
    match String.substr_index inner ~pattern:"::" with
    | None ->
      (match count_ipv6_side ~allow_trailing_ipv4:true inner with
       | Some 8 -> true
       | _ -> false)
    | Some idx ->
      let left = String.prefix inner idx in
      let right = String.drop_prefix inner (idx + 2) in
      (* Reject multiple "::" occurrences (e.g. "[:::]" or "[1::2::3]") and stray colons *)
      if
        String.is_substring right ~substring:"::"
        || String.is_prefix right ~prefix:":"
        || String.is_suffix left ~suffix:":"
      then false
      else (
        match
          ( count_ipv6_side ~allow_trailing_ipv4:false left
          , count_ipv6_side ~allow_trailing_ipv4:true right )
        with
        | Some l, Some r -> l + r < 8
        | _ -> false))
;;

let is_valid_hostname_label label =
  (not (String.is_empty label))
  && String.length label <= 63
  && (not (Char.equal label.[0] '-'))
  && (not (Char.equal label.[String.length label - 1] '-'))
  && String.for_all label ~f:(fun c -> Char.is_alphanum c || Char.equal c '-')
;;

let looks_like_numeric_label label =
  (not (String.is_empty label))
  && (String.for_all label ~f:Char.is_digit
      ||
      let lower = String.lowercase label in
      String.is_prefix lower ~prefix:"0x"
      && String.for_all (String.drop_prefix lower 2) ~f:Char.is_hex_digit)
;;

let is_valid_host host =
  if String.is_empty host
  then false
  else if Char.equal host.[0] '['
  then is_valid_ipv6 host
  else (
    let labels = String.split host ~on:'.' in
    let last_label = List.last_exn labels in
    if looks_like_numeric_label last_label
    then is_valid_ipv4 host
    else List.for_all labels ~f:is_valid_hostname_label)
;;

let validate_port_string port_str =
  if String.is_empty port_str || not (String.for_all port_str ~f:Char.is_digit)
  then Or_error.error_s [%message "URL port must be a valid integer" (port_str : string)]
  else (
    match Int.of_string_opt port_str with
    | Some port when port >= 1 && port <= 65535 -> Ok ()
    | _ ->
      Or_error.error_s [%message "URL port must be in range 1..65535" (port_str : string)])
;;

let extract_raw_authority raw =
  match String.substr_index raw ~pattern:"://" with
  | None -> Or_error.error_s [%message "URL must include scheme://" (raw : string)]
  | Some idx ->
    let scheme = String.prefix raw idx |> String.lowercase in
    if not (String.equal scheme "http" || String.equal scheme "https")
    then
      Or_error.error_s
        [%message "URL scheme must be http or https" (raw : string) (scheme : string)]
    else (
      let after_scheme = String.drop_prefix raw (idx + 3) in
      let stop =
        String.lfindi after_scheme ~f:(fun _ c ->
          Char.equal c '/' || Char.equal c '?' || Char.equal c '#')
        |> Option.value ~default:(String.length after_scheme)
      in
      let authority = String.prefix after_scheme stop in
      if String.is_empty authority
      then Or_error.error_s [%message "URL host must not be empty" (raw : string)]
      else if String.mem authority '@'
      then
        Or_error.error_s
          [%message "URL must not contain userinfo credentials" (raw : string)]
      else Ok authority)
;;

let validate_authority authority =
  let open Or_error.Let_syntax in
  if Char.equal authority.[0] '['
  then (
    match String.index authority ']' with
    | None -> Or_error.error_s [%message "unclosed IPv6 host in URL" (authority : string)]
    | Some close_idx ->
      let host = String.prefix authority (close_idx + 1) in
      let rest = String.drop_prefix authority (close_idx + 1) in
      let%bind () =
        if is_valid_ipv6 host
        then Ok ()
        else Or_error.error_s [%message "invalid IPv6 host in URL" (host : string)]
      in
      if String.is_empty rest
      then Ok ()
      else if Char.equal rest.[0] ':'
      then validate_port_string (String.drop_prefix rest 1)
      else
        Or_error.error_s [%message "invalid authority suffix in URL" (authority : string)])
  else (
    match String.split authority ~on:':' with
    | [ host ] ->
      if is_valid_host host
      then Ok ()
      else Or_error.error_s [%message "invalid host in URL" (host : string)]
    | [ host; port_str ] ->
      let%bind () =
        if is_valid_host host
        then Ok ()
        else Or_error.error_s [%message "invalid host in URL" (host : string)]
      in
      validate_port_string port_str
    | _ -> Or_error.error_s [%message "invalid authority in URL" (authority : string)])
;;

let of_string raw =
  let open Or_error.Let_syntax in
  let trimmed = String.strip raw in
  if String.is_empty trimmed
  then Or_error.error_string "URL must not be empty"
  else if has_forbidden_chars trimmed
  then
    Or_error.error_s
      [%message
        "URL must not contain whitespace or control characters" (trimmed : string)]
  else (
    let%bind authority = extract_raw_authority trimmed in
    let%bind () = validate_authority authority in
    let uri = Uri.of_string trimmed in
    match Uri.scheme uri, Uri.host uri with
    | Some ("http" | "https"), Some host when not (String.is_empty host) -> Ok trimmed
    | scheme, host ->
      Or_error.error_s
        [%message
          "URL must be a valid http:// or https:// URL"
            (trimmed : string)
            (scheme : string option)
            (host : string option)])
;;

let of_origin_string raw =
  let open Or_error.Let_syntax in
  let%bind url = of_string raw in
  let uri = Uri.of_string url in
  let path = Uri.path uri in
  let has_unsupported_path = not (String.is_empty path || String.equal path "/") in
  let has_query = (not (List.is_empty (Uri.query uri))) || String.mem url '?' in
  let has_fragment = Option.is_some (Uri.fragment uri) || String.mem url '#' in
  if has_unsupported_path || has_query || has_fragment
  then
    Or_error.error_s
      [%message
        "site base_url must be a plain origin (scheme://host[:port]) without path, \
         query, or fragment"
          (url : string)]
  else Ok (String.rstrip url ~drop:(Char.equal '/'))
;;

let to_string t = t
let to_string_no_trailing_slash t = String.rstrip t ~drop:(Char.equal '/')
let to_uri t = Uri.of_string t
