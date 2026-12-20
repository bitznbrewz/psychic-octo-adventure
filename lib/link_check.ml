open! Core

let is_external_scheme target =
  let lower = String.lowercase target in
  List.exists [ "http://"; "https://"; "mailto:"; "tel:"; "data:" ] ~f:(fun prefix ->
    String.is_prefix lower ~prefix)
;;

let split_fragment target =
  match String.lsplit2 target ~on:'#' with
  | Some (before, frag) -> before, Some frag
  | None -> target, None
;;

let strip_query path =
  match String.lsplit2 path ~on:'?' with
  | Some (before, _) -> before
  | None -> path
;;

let resolve_internal_path ~current_slug raw_path =
  let cleaned = strip_query raw_path in
  if String.is_empty cleaned
  then sprintf "/blog/%s/" (Slug.to_string current_slug)
  else if Char.equal cleaned.[0] '/'
  then cleaned
  else (
    let base =
      Uri.of_string (sprintf "https://bitz.local/blog/%s/" (Slug.to_string current_slug))
    in
    let resolved = Uri.resolve "" base (Uri.of_string cleaned) in
    Uri.path resolved)
;;

let candidate_rel_paths url_path =
  let trimmed = String.strip url_path |> String.lstrip ~drop:(Char.equal '/') in
  let no_trailing = String.rstrip trimmed ~drop:(Char.equal '/') in
  let candidates =
    if String.is_empty no_trailing
    then [ "index.html" ]
    else if String.is_suffix trimmed ~suffix:"/"
    then [ no_trailing ^ "/index.html" ]
    else [ no_trailing; no_trailing ^ "/index.html" ]
  in
  List.filter_map candidates ~f:(fun s -> Rel_path.of_string s |> Or_error.ok)
;;

let target_article_slug url_path =
  let trimmed =
    url_path
    |> String.lstrip ~drop:(Char.equal '/')
    |> String.rstrip ~drop:(Char.equal '/')
  in
  match String.split trimmed ~on:'/' with
  | [ "blog"; slug_raw ] -> Slug.of_string slug_raw |> Or_error.ok
  | _ -> None
;;

let check_article ~site ~output_paths (meta : Post.metadata) (article : Post.article) =
  let diags = ref [] in
  let add ?line ~field msg =
    diags := Diagnostic.create ~path:meta.source_path ?line ~field msg :: !diags
  in
  (* Check optional ogImagePath exists in output assets *)
  Option.iter article.og_image ~f:(fun img_path ->
    if not (Set.mem output_paths img_path)
    then
      add
        ~field:"ogImagePath"
        (sprintf "referenced OG image '/%s' does not exist" (Rel_path.to_string img_path)));
  (* Check every link and image reference in the article body *)
  List.iter (Markdown.links article.body) ~f:(fun { target; line; is_image } ->
    let field = if is_image then "image" else "link" in
    let trimmed = String.strip target in
    if String.is_empty trimmed
    then add ~line ~field "empty link destination"
    else if is_external_scheme trimmed
    then ()
    else (
      let raw_path, frag_opt = split_fragment trimmed in
      if String.is_empty raw_path
      then (
        match frag_opt with
        | None | Some "" -> add ~line ~field "empty fragment '#'"
        | Some frag ->
          if not (Set.mem (Markdown.heading_ids article.body) frag)
          then
            add
              ~line
              ~field
              (sprintf "unknown heading fragment '#%s' in current article" frag))
      else (
        let resolved_path = resolve_internal_path ~current_slug:meta.slug raw_path in
        let candidates = candidate_rel_paths resolved_path in
        let exists = List.exists candidates ~f:(Set.mem output_paths) in
        if not exists
        then add ~line ~field (sprintf "unknown internal destination %S" trimmed)
        else (
          match frag_opt with
          | None -> ()
          | Some "" ->
            add ~line ~field (sprintf "empty fragment in destination %S" trimmed)
          | Some frag ->
            (match target_article_slug resolved_path with
             | None -> ()
             | Some target_slug ->
               (match Site.find_article site target_slug with
                | None -> ()
                | Some (_, target_article) ->
                  if not (Set.mem (Markdown.heading_ids target_article.body) frag)
                  then
                    add
                      ~line
                      ~field
                      (sprintf
                         "unknown heading fragment '#%s' in article '/blog/%s/'"
                         frag
                         (Slug.to_string target_slug))))))));
  List.rev !diags
;;

let check ~site ~output_paths =
  Site.articles site
  |> List.concat_map ~f:(fun (meta, article) ->
    check_article ~site ~output_paths meta article)
  |> Diagnostic.sort
;;
