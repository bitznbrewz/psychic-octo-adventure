open! Core

module Raw = struct
  type t =
    { title : string
    ; description : string
    ; base_url : string
    ; author : string
    ; github_url : string option [@sexp.option]
    ; x_url : string option [@sexp.option]
    }
  [@@deriving sexp]
end

type t =
  { title : string
  ; description : string
  ; base_url : External_url.t
  ; author : string
  ; github_url : External_url.t option
  ; x_url : External_url.t option
  }
[@@deriving sexp_of, fields ~getters]

let non_empty_xml_text ~field value =
  let open Or_error.Let_syntax in
  let trimmed = String.strip value in
  if String.is_empty trimmed
  then Or_error.error_s [%message "config field must not be empty" (field : string)]
  else (
    let%map () = Frontmatter.validate_xml_utf8 ~field trimmed in
    trimmed)
;;

let validate_optional_url ~field = function
  | None -> Ok None
  | Some raw ->
    External_url.of_string raw
    |> Or_error.tag ~tag:(sprintf "invalid %s" field)
    |> Or_error.map ~f:Option.some
;;

let of_sexp_string contents =
  let open Or_error.Let_syntax in
  let%bind raw =
    Or_error.try_with (fun () -> Sexp.of_string contents |> Raw.t_of_sexp)
    |> Or_error.tag ~tag:"failed to parse site.sexp"
  in
  let%map title = non_empty_xml_text ~field:"title" raw.title
  and description = non_empty_xml_text ~field:"description" raw.description
  and base_url =
    External_url.of_origin_string raw.base_url |> Or_error.tag ~tag:"invalid base_url"
  and author = non_empty_xml_text ~field:"author" raw.author
  and github_url = validate_optional_url ~field:"github_url" raw.github_url
  and x_url = validate_optional_url ~field:"x_url" raw.x_url in
  { title; description; base_url; author; github_url; x_url }
;;
