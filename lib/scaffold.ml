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
  let len = String.length s in
  let rec loop pos =
    if pos >= len
    then ()
    else (
      let dec = Stdlib.String.get_utf_8_uchar s pos in
      let u = Stdlib.Uchar.utf_decode_uchar dec in
      let code = Stdlib.Uchar.to_int u in
      let step = Stdlib.Uchar.utf_decode_length dec in
      (match code with
       | 0x5C -> Buffer.add_string buf "\\\\"
       | 0x22 -> Buffer.add_string buf "\\\""
       | 0x0A -> Buffer.add_string buf "\\n"
       | 0x0D -> Buffer.add_string buf "\\r"
       | 0x09 -> Buffer.add_string buf "\\t"
       | 0x2028 -> Buffer.add_string buf "\\u2028"
       | 0x2029 -> Buffer.add_string buf "\\u2029"
       | c when c < 0x20 || c = 0x7F || (c >= 0x80 && c <= 0x9F) ->
         Buffer.add_string buf (sprintf "\\x%02X" c)
       | _ -> Buffer.add_substring buf s ~pos ~len:step);
      loop (pos + step))
  in
  loop 0;
  Buffer.contents buf
;;

let render_draft_post ~title ~date ~tags =
  let open Or_error.Let_syntax in
  let trimmed_title = String.strip title in
  let%bind () =
    if String.is_empty trimmed_title
    then Or_error.error_string "post title must not be empty"
    else Frontmatter.validate_yaml_text ~field:"title" trimmed_title
  in
  let sorted_tags = List.dedup_and_sort tags ~compare:Tag.compare in
  let tags_line =
    if List.is_empty sorted_tags
    then ""
    else (
      let rendered =
        List.map sorted_tags ~f:(fun tag ->
          sprintf "\"%s\"" (escape_yaml_double_quoted (Tag.to_string tag)))
        |> String.concat ~sep:", "
      in
      sprintf "tags: [%s]\n" rendered)
  in
  let contents =
    sprintf
      "---\n\
       external: false\n\
       draft: true\n\
       title: \"%s\"\n\
       description: \"\"\n\
       date: %s\n\
       %s---\n\n\
       Write your post here.\n"
      (escape_yaml_double_quoted trimmed_title)
      (Date.to_string date)
      tags_line
  in
  (* Verify the generated draft parses cleanly through the frontmatter + post pipeline *)
  let dummy_path = Rel_path.of_string "content/blog/draft.md" |> Or_error.ok_exn in
  let%map _parsed =
    Post.of_source { Source.path = dummy_path; slug_raw = "draft"; contents }
  in
  contents
;;
