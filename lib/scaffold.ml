open! Core

let suggest_slug title =
  let buf = Buffer.create (String.length title) in
  let prev_dash = ref true in
  String.iter title ~f:(fun c ->
    let c = Char.lowercase c in
    if Char.is_alphanum c
    then (
      Buffer.add_char buf c;
      prev_dash := false)
    else if not !prev_dash
    then (
      Buffer.add_char buf '-';
      prev_dash := true));
  let raw = Buffer.contents buf |> String.rstrip ~drop:(Char.equal '-') in
  if String.is_empty raw
  then
    Or_error.error_s
      [%message
        "cannot derive slug from title with no ASCII alphanumeric characters"
          (title : string)]
  else Slug.of_string raw
;;

let escape_yaml_double_quoted s =
  let buf = Buffer.create (String.length s) in
  String.iter s ~f:(function
    | '\\' -> Buffer.add_string buf "\\\\"
    | '"' -> Buffer.add_string buf "\\\""
    | '\n' -> Buffer.add_string buf "\\n"
    | '\r' -> Buffer.add_string buf "\\r"
    | '\t' -> Buffer.add_string buf "\\t"
    | c -> Buffer.add_char buf c);
  Buffer.contents buf
;;

let render_draft_post ~title ~date ~tags =
  let sorted_tags = List.dedup_and_sort tags ~compare:Tag.compare in
  let tags_line =
    if List.is_empty sorted_tags
    then ""
    else (
      let rendered = List.map sorted_tags ~f:Tag.to_string |> String.concat ~sep:", " in
      sprintf "tags: [%s]\n" rendered)
  in
  sprintf
    "---\n\
     external: false\n\
     draft: true\n\
     title: \"%s\"\n\
     description: \"\"\n\
     date: %s\n\
     %s---\n\n\
     Write your post here.\n"
    (escape_yaml_double_quoted (String.strip title))
    (Date.to_string date)
    tags_line
;;
