open! Core

type t = string [@@deriving compare, equal, sexp_of]

let has_forbidden_chars s =
  String.exists s ~f:(fun c ->
    let code = Char.to_int c in
    code <= 0x20 || code = 0x7F)
;;

let is_valid_hostname_label label =
  (not (String.is_empty label))
  && String.length label <= 63
  && (not (Char.equal label.[0] '-'))
  && (not (Char.equal label.[String.length label - 1] '-'))
  && String.for_all label ~f:(fun c -> Char.is_alphanum c || Char.equal c '-')
;;

let is_valid_ipv6 host =
  String.length host >= 2
  && Char.equal host.[0] '['
  && Char.equal host.[String.length host - 1] ']'
  &&
  let inner = String.sub host ~pos:1 ~len:(String.length host - 2) in
  (not (String.is_empty inner))
  && String.for_all inner ~f:(fun c ->
    Char.is_hex_digit c || Char.equal c ':' || Char.equal c '.')
;;

let is_valid_host host =
  if String.is_empty host
  then false
  else if Char.equal host.[0] '['
  then is_valid_ipv6 host
  else host |> String.split ~on:'.' |> List.for_all ~f:is_valid_hostname_label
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
