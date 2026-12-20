open! Core

let is_xml_1_0_scalar code =
  code = 0x09
  || code = 0x0A
  || code = 0x0D
  || (code >= 0x20 && code <= 0xD7FF)
  || (code >= 0xE000 && code <= 0xFFFD)
  || (code >= 0x10000 && code <= 0x10FFFF)
;;

let is_yaml_control code = code = 0x7F || (code >= 0x80 && code <= 0x9F)

let validate_utf8_with ~reject_yaml_controls ~field s =
  let len = String.length s in
  let rec loop pos =
    if pos >= len
    then Ok ()
    else (
      let dec = Stdlib.String.get_utf_8_uchar s pos in
      if not (Stdlib.Uchar.utf_decode_is_valid dec)
      then
        Or_error.error_s
          [%message "text contains invalid UTF-8 sequence" (field : string) (pos : int)]
      else (
        let code = Stdlib.Uchar.utf_decode_uchar dec |> Stdlib.Uchar.to_int in
        if not (is_xml_1_0_scalar code)
        then
          Or_error.error_s
            [%message
              "text contains XML-incompatible Unicode scalar"
                (field : string)
                ~codepoint:(sprintf "U+%04X" code)]
        else if reject_yaml_controls && is_yaml_control code
        then
          Or_error.error_s
            [%message
              "text contains YAML-restricted control character"
                (field : string)
                ~codepoint:(sprintf "U+%04X" code)]
        else loop (pos + Stdlib.Uchar.utf_decode_length dec)))
  in
  loop 0
;;

let validate_xml_utf8 ~field s = validate_utf8_with ~reject_yaml_controls:false ~field s
let validate_yaml_text ~field s = validate_utf8_with ~reject_yaml_controls:true ~field s

let parse_iso_date ~field raw =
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
      [%message "date must be in YYYY-MM-DD format" (field : string) (trimmed : string)]
  else (
    match Date.of_string trimmed with
    | date -> Ok date
    | exception _ ->
      Or_error.error_s
        [%message "invalid calendar date" (field : string) (trimmed : string)])
;;

let verify_single_yaml_document yaml_block =
  match Yaml.Stream.parser yaml_block with
  | Error (`Msg msg) -> Or_error.error_s [%message "failed to parse YAML" (msg : string)]
  | Ok parser ->
    let rec consume docs =
      match Yaml.Stream.do_parse parser with
      | Error (`Msg msg) ->
        Or_error.error_s [%message "failed to parse YAML" (msg : string)]
      | Ok (Yaml.Stream.Event.Stream_end, _) ->
        if docs > 1
        then
          Or_error.error_s
            [%message "YAML must contain at most one document" (docs : int)]
        else Ok ()
      | Ok (Yaml.Stream.Event.Document_start _, _) -> consume (docs + 1)
      | Ok (Yaml.Stream.Event.Alias { anchor }, _) ->
        Or_error.error_s [%message "YAML aliases are not supported" (anchor : string)]
      | Ok (Yaml.Stream.Event.Nothing, _) -> Ok ()
      | Ok (_, _) -> consume docs
    in
    consume 0
;;

let rec check_no_merge_keys = function
  | `O pairs ->
    List.fold_result pairs ~init:() ~f:(fun () (key, value) ->
      if String.equal key "<<"
      then Or_error.error_string "YAML merge key ('<<') is not supported"
      else check_no_merge_keys value)
  | `A items ->
    List.fold_result items ~init:() ~f:(fun () item -> check_no_merge_keys item)
  | `Null | `Bool _ | `Float _ | `String _ -> Ok ()
;;

let parse_single_yaml_value yaml_block =
  let open Or_error.Let_syntax in
  let%bind () = verify_single_yaml_document yaml_block in
  match Yaml.of_string yaml_block with
  | Error (`Msg msg) -> Or_error.error_s [%message "failed to parse YAML" (msg : string)]
  | Ok value ->
    let%map () = check_no_merge_keys value in
    value
;;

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
      let open Or_error.Let_syntax in
      let trimmed = String.strip s in
      if String.is_empty trimmed
      then
        Or_error.error_s [%message "frontmatter field must not be empty" (key : string)]
      else (
        let%map () = validate_xml_utf8 ~field:key trimmed in
        trimmed)
    | Some other -> type_error ~key ~expected:"string" other
  ;;

  let optional_string t key =
    match find t key with
    | None | Some `Null -> Ok None
    | Some (`String s) ->
      let open Or_error.Let_syntax in
      let trimmed = String.strip s in
      if String.is_empty trimmed
      then Ok None
      else (
        let%map () = validate_xml_utf8 ~field:key trimmed in
        Some trimmed)
    | Some other -> type_error ~key ~expected:"string" other
  ;;

  let optional_string_list t key =
    match find t key with
    | None -> Ok []
    | Some (`A items) ->
      List.mapi items ~f:(fun idx item ->
        match item with
        | `String s ->
          let open Or_error.Let_syntax in
          let trimmed = String.strip s in
          if String.is_empty trimmed
          then
            Or_error.error_s
              [%message
                "frontmatter list item must not be empty" (key : string) (idx : int)]
          else (
            let%map () = validate_xml_utf8 ~field:(sprintf "%s[%d]" key idx) trimmed in
            trimmed)
        | other -> type_error ~key:(sprintf "%s[%d]" key idx) ~expected:"string" other)
      |> Or_error.combine_errors
    | Some other -> type_error ~key ~expected:"string list" other
  ;;

  let required_bool t key =
    match find t key with
    | None ->
      Or_error.error_s [%message "missing required frontmatter field" (key : string)]
    | Some (`Bool b) -> Ok b
    | Some other -> type_error ~key ~expected:"bool" other
  ;;

  let optional_bool t key ~default =
    match find t key with
    | None -> Ok default
    | Some (`Bool b) -> Ok b
    | Some other -> type_error ~key ~expected:"bool" other
  ;;

  let required_date t key =
    match find t key with
    | None | Some `Null ->
      Or_error.error_s [%message "missing required frontmatter field" (key : string)]
    | Some (`String s) -> parse_iso_date ~field:key s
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

(* Recognizes a [---] frontmatter delimiter strictly at column 0, allowing only optional
   trailing spaces or tabs so indented [---] lines inside YAML block scalars cannot close
   frontmatter early. *)
let is_column_zero_delimiter line =
  String.is_prefix line ~prefix:"---"
  && String.for_all (String.drop_prefix line 3) ~f:(fun c ->
    Char.equal c ' ' || Char.equal c '\t')
;;

let split_frontmatter raw =
  let lines = normalize_newlines raw |> String.split ~on:'\n' in
  match lines with
  | first :: rest when is_column_zero_delimiter first ->
    let rec loop acc line_no = function
      | [] ->
        Or_error.error_string
          "unterminated YAML frontmatter block (missing closing '---')"
      | line :: tl when is_column_zero_delimiter line ->
        let yaml_block = List.rev acc |> String.concat ~sep:"\n" in
        let body = String.concat tl ~sep:"\n" in
        Ok (yaml_block, body, line_no + 1)
      | line :: tl -> loop (line :: acc) (line_no + 1) tl
    in
    loop [] 2 rest
  | _ ->
    Or_error.error_string
      "document must begin with a column-zero '---' YAML frontmatter delimiter"
;;

let parse_yaml_mapping yaml_block =
  let open Or_error.Let_syntax in
  match%bind parse_single_yaml_value yaml_block with
  | `O pairs ->
    List.fold_result pairs ~init:String.Map.empty ~f:(fun acc (key, value) ->
      match Map.add acc ~key ~data:value with
      | `Ok map -> Ok map
      | `Duplicate ->
        Or_error.error_s [%message "duplicate key in YAML frontmatter" (key : string)])
  | `Null -> Ok String.Map.empty
  | _ -> Or_error.error_string "YAML frontmatter must be a key-value mapping"
;;

let parse raw =
  let open Or_error.Let_syntax in
  let%bind yaml_block, body, body_start_line = split_frontmatter raw in
  let%map fields = parse_yaml_mapping yaml_block in
  { fields; body; body_start_line }
;;
