open! Core

module Fields = struct
  type t = Yaml.value String.Map.t

  let find t key = Map.find t key

  let type_error ~key ~expected actual =
    let actual_kind =
      match actual with
      | `Null -> "null"
      | `Bool _ -> "bool"
      | `Float _ -> "number"
      | `String _ -> "string"
      | `A _ -> "list"
      | `O _ -> "mapping"
    in
    Or_error.error_s
      [%message
        "frontmatter field has unexpected type"
          (key : string)
          (expected : string)
          (actual_kind : string)]
  ;;

  let required_string t key =
    match find t key with
    | None | Some `Null ->
      Or_error.error_s [%message "missing required frontmatter field" (key : string)]
    | Some (`String s) ->
      let trimmed = String.strip s in
      if String.is_empty trimmed
      then
        Or_error.error_s [%message "frontmatter field must not be empty" (key : string)]
      else Ok trimmed
    | Some other -> type_error ~key ~expected:"string" other
  ;;

  let optional_string t key =
    match find t key with
    | None | Some `Null -> Ok None
    | Some (`String s) ->
      let trimmed = String.strip s in
      if String.is_empty trimmed then Ok None else Ok (Some trimmed)
    | Some other -> type_error ~key ~expected:"string" other
  ;;

  let required_bool t key =
    match find t key with
    | None | Some `Null ->
      Or_error.error_s [%message "missing required frontmatter field" (key : string)]
    | Some (`Bool b) -> Ok b
    | Some other -> type_error ~key ~expected:"bool" other
  ;;

  let optional_bool t key ~default =
    match find t key with
    | None | Some `Null -> Ok default
    | Some (`Bool b) -> Ok b
    | Some other -> type_error ~key ~expected:"bool" other
  ;;

  let parse_iso_date ~key raw =
    let trimmed = String.strip raw in
    let is_yyyy_mm_dd =
      String.length trimmed = 10
      && Char.equal trimmed.[4] '-'
      && Char.equal trimmed.[7] '-'
      && String.for_alli trimmed ~f:(fun i c -> i = 4 || i = 7 || Char.is_digit c)
    in
    if not is_yyyy_mm_dd
    then
      Or_error.error_s
        [%message
          "frontmatter date must be in YYYY-MM-DD format"
            (key : string)
            (trimmed : string)]
    else
      Or_error.try_with (fun () -> Date.of_string trimmed)
      |> Or_error.tag_s
           ~tag:[%message "invalid calendar date" (key : string) (trimmed : string)]
  ;;

  let required_date t key =
    match find t key with
    | None | Some `Null ->
      Or_error.error_s [%message "missing required frontmatter field" (key : string)]
    | Some (`String s) -> parse_iso_date ~key s
    | Some other -> type_error ~key ~expected:"YYYY-MM-DD date" other
  ;;

  let required_url t key =
    let open Or_error.Let_syntax in
    let%bind raw = required_string t key in
    External_url.of_string raw
    |> Or_error.tag_s ~tag:[%message "invalid URL in frontmatter" (key : string)]
  ;;

  let optional_url t key =
    let open Or_error.Let_syntax in
    match%bind optional_string t key with
    | None -> Ok None
    | Some raw ->
      External_url.of_string raw
      |> Or_error.tag_s ~tag:[%message "invalid URL in frontmatter" (key : string)]
      |> Or_error.map ~f:Option.some
  ;;

  let optional_rel_path t key =
    let open Or_error.Let_syntax in
    match%bind optional_string t key with
    | None -> Ok None
    | Some raw ->
      let stripped = String.lstrip raw ~drop:(Char.equal '/') in
      Rel_path.of_string stripped
      |> Or_error.tag_s ~tag:[%message "invalid path in frontmatter" (key : string)]
      |> Or_error.map ~f:Option.some
  ;;
end

type split =
  { fields : Fields.t
  ; body : string
  ; body_start_line : int
  }

let normalize_newlines s = String.substr_replace_all s ~pattern:"\r\n" ~with_:"\n"

let split_frontmatter raw =
  let lines = normalize_newlines raw |> String.split ~on:'\n' in
  match lines with
  | first :: rest when String.equal (String.strip first) "---" ->
    let rec loop acc line_no = function
      | [] ->
        Or_error.error_string
          "unterminated YAML frontmatter block (missing closing '---')"
      | line :: tl when String.equal (String.strip line) "---" ->
        let yaml_block = List.rev acc |> String.concat ~sep:"\n" in
        let body = String.concat tl ~sep:"\n" in
        Ok (yaml_block, body, line_no + 1)
      | line :: tl -> loop (line :: acc) (line_no + 1) tl
    in
    loop [] 2 rest
  | _ ->
    Or_error.error_string "document must begin with a '---' YAML frontmatter delimiter"
;;

let parse_yaml_mapping yaml_block =
  match Yaml.of_string yaml_block with
  | Error (`Msg msg) ->
    Or_error.error_s [%message "failed to parse YAML frontmatter" (msg : string)]
  | Ok (`O pairs) ->
    List.fold_result pairs ~init:String.Map.empty ~f:(fun acc (key, value) ->
      match Map.add acc ~key ~data:value with
      | `Ok map -> Ok map
      | `Duplicate ->
        Or_error.error_s [%message "duplicate key in YAML frontmatter" (key : string)])
  | Ok `Null -> Ok String.Map.empty
  | Ok _ -> Or_error.error_string "YAML frontmatter must be a key-value mapping"
;;

let parse raw =
  let open Or_error.Let_syntax in
  let%bind yaml_block, body, body_start_line = split_frontmatter raw in
  let%map fields = parse_yaml_mapping yaml_block in
  { fields; body; body_start_line }
;;
