open! Core

let image_extensions =
  String.Set.of_list [ ".png"; ".jpg"; ".jpeg"; ".gif"; ".webp"; ".svg"; ".avif"; ".ico" ]
;;

let has_image_extension rel_path =
  let s = Rel_path.to_string rel_path in
  match String.rsplit2 s ~on:'.' with
  | Some (_, ext) -> Set.mem image_extensions ("." ^ String.lowercase ext)
  | None -> false
;;

let is_scheme_char c =
  Char.is_alphanum c || Char.equal c '+' || Char.equal c '-' || Char.equal c '.'
;;

let extract_scheme target =
  let stop =
    String.lfindi target ~f:(fun _ c ->
      Char.equal c ':' || Char.equal c '/' || Char.equal c '?' || Char.equal c '#')
  in
  match stop with
  | Some idx when idx > 0 && Char.equal target.[idx] ':' ->
    let scheme = String.prefix target idx in
    if Char.is_alpha scheme.[0] && String.for_all scheme ~f:is_scheme_char
    then Some (String.lowercase scheme)
    else None
  | _ -> None
;;

type target_classification =
  | Allowed_external
  | Unsafe_scheme of string
  | Invalid_external_url of string
  | Internal_relative of string

type origin =
  { scheme : string
  ; host : string
  ; port : int option
  }

let effective_port ~scheme uri =
  match Uri.port uri with
  | Some p -> Some p
  | None ->
    (match scheme with
     | "http" -> Some 80
     | "https" -> Some 443
     | _ -> None)
;;

let origin_of_base_url base_url =
  let uri = External_url.to_uri base_url in
  let scheme = Uri.scheme uri |> Option.value ~default:"https" |> String.lowercase in
  let host = Uri.host uri |> Option.value ~default:"" |> String.lowercase in
  let port = effective_port ~scheme uri in
  { scheme; host; port }
;;

let is_same_origin ~site_origin uri =
  match Uri.scheme uri, Uri.host uri with
  | Some s, Some h ->
    let scheme = String.lowercase s in
    let host = String.lowercase h in
    let port = effective_port ~scheme uri in
    String.equal scheme site_origin.scheme
    && String.equal host site_origin.host
    && Option.equal Int.equal port site_origin.port
  | _ -> false
;;

let strip_scheme_and_authority target =
  let after_slashes =
    match String.substr_index target ~pattern:"://" with
    | Some idx -> String.drop_prefix target (idx + 3)
    | None -> String.drop_prefix target 2
  in
  let stop =
    String.lfindi after_slashes ~f:(fun _ c ->
      Char.equal c '/' || Char.equal c '?' || Char.equal c '#')
    |> Option.value ~default:(String.length after_slashes)
  in
  let suffix = String.drop_prefix after_slashes stop in
  if String.is_empty suffix
  then "/"
  else if Char.equal suffix.[0] '/'
  then suffix
  else "/" ^ suffix
;;

(* Aligns strictly with Cmarkit's safe renderer ([Cmarkit.Inline.Link.is_unsafe]) so any
   destination Cmarkit would blank to "" (e.g. uppercase data:image/PNG or missing comma)
   is rejected here as well, validates network authorities on HTTP(S) and protocol-relative
   URLs, resolves same-origin URLs into internal checks, and restricts images to HTTP(S)
   and safe data:image URIs. *)
let classify_target ~site_origin ~is_image target =
  if Cmarkit.Inline.Link.is_unsafe target
  then (
    let reason =
      match extract_scheme target with
      | Some "data" -> "data (unsafe or malformed data:image URI)"
      | Some s -> s
      | None -> "unsafe"
    in
    Unsafe_scheme reason)
  else if String.is_prefix target ~prefix:"//"
  then (
    let synthetic = site_origin.scheme ^ ":" ^ target in
    match External_url.of_string synthetic with
    | Error err -> Invalid_external_url (Error.to_string_hum err)
    | Ok valid ->
      let uri = External_url.to_uri valid in
      if is_same_origin ~site_origin uri
      then Internal_relative (strip_scheme_and_authority target)
      else Allowed_external)
  else (
    match extract_scheme target with
    | None -> Internal_relative target
    | Some ("http" | "https") ->
      (match External_url.of_string target with
       | Error err -> Invalid_external_url (Error.to_string_hum err)
       | Ok valid ->
         let uri = External_url.to_uri valid in
         if is_same_origin ~site_origin uri
         then Internal_relative (strip_scheme_and_authority target)
         else Allowed_external)
    | Some "data" -> Allowed_external
    | Some (("mailto" | "tel") as s) ->
      if is_image
      then Unsafe_scheme (sprintf "%s (not valid for image)" s)
      else Allowed_external
    | Some other -> Unsafe_scheme other)
;;

let validate_pct_encoding s =
  let len = String.length s in
  let rec loop i =
    if i >= len
    then Ok ()
    else if Char.equal s.[i] '%'
    then
      if i + 2 < len && Char.is_hex_digit s.[i + 1] && Char.is_hex_digit s.[i + 2]
      then loop (i + 3)
      else Or_error.error_s [%message "malformed percent-encoding in URI" (s : string)]
    else loop (i + 1)
  in
  loop 0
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

(* Reject percent-encoded dot segments (%2e / %2E / %2e%2e) and encoded path separators
   BEFORE Uri.resolve collapses dot segments, while preserving ordinary unencoded
   relative-path normalization (../, ./). *)
let validate_raw_encoded_segments raw_path =
  let open Or_error.Let_syntax in
  let%bind () = validate_pct_encoding raw_path in
  raw_path
  |> String.split ~on:'/'
  |> List.map ~f:(fun seg ->
    if not (String.mem seg '%')
    then Ok ()
    else (
      let dec = Uri.pct_decode seg in
      if
        String.is_empty dec
        || String.equal dec "."
        || String.equal dec ".."
        || String.exists dec ~f:(fun c ->
          Char.equal c '/' || Char.equal c '\\' || Char.equal c '\000')
      then
        Or_error.error_s
          [%message "percent-encoded path segment is unsafe or invalid" (seg : string)]
      else Ok ()))
  |> Or_error.combine_errors_unit
;;

let decode_path_segments raw_resolved_path =
  let open Or_error.Let_syntax in
  let%bind () = validate_pct_encoding raw_resolved_path in
  let has_trailing_slash =
    String.length raw_resolved_path > 1 && String.is_suffix raw_resolved_path ~suffix:"/"
  in
  let raw_segments =
    raw_resolved_path |> String.split ~on:'/' |> List.filter ~f:(Fn.non String.is_empty)
  in
  let%map decoded =
    List.map raw_segments ~f:(fun seg ->
      let dec = Uri.pct_decode seg in
      if
        String.is_empty dec
        || String.equal dec "."
        || String.equal dec ".."
        || String.exists dec ~f:(fun c ->
          Char.equal c '/' || Char.equal c '\\' || Char.equal c '\000')
      then
        Or_error.error_s
          [%message "decoded path segment is unsafe or invalid" (seg : string)]
      else Ok dec)
    |> Or_error.combine_errors
  in
  decoded, has_trailing_slash
;;

let candidate_rel_paths ~current_slug raw_path =
  let open Or_error.Let_syntax in
  let cleaned = strip_query raw_path in
  let%bind () = validate_raw_encoded_segments cleaned in
  let base =
    Uri.of_string (sprintf "https://bitz.local/blog/%s/" (Slug.to_string current_slug))
  in
  let resolved_path = Uri.resolve "" base (Uri.of_string cleaned) |> Uri.path in
  let%bind decoded_segments, has_trailing_slash = decode_path_segments resolved_path in
  let candidate_segment_lists =
    match decoded_segments with
    | [] -> [ [ "index.html" ] ]
    | segs when has_trailing_slash -> [ segs @ [ "index.html" ] ]
    | segs -> [ segs; segs @ [ "index.html" ] ]
  in
  Ok
    (List.filter_map candidate_segment_lists ~f:(fun segs ->
       Rel_path.of_segments segs |> Or_error.ok))
;;

let check_article
      ~site_origin
      ~generated_paths
      ~asset_paths
      ~page_anchors
      ~article_base_anchors
      ~ignored_paths
      (article : Post.checkable_article)
  =
  let diags = ref [] in
  let add ?line ~field msg =
    diags := Diagnostic.create ~path:article.source_path ?line ~field msg :: !diags
  in
  let self_anchors = Set.union article_base_anchors (Markdown.anchor_ids article.body) in
  (* Validate ogImagePath points to a real copied image asset (never generated HTML) *)
  Option.iter article.og_image ~f:(fun img_path ->
    if not (Set.mem asset_paths img_path)
    then
      add
        ~field:"ogImagePath"
        (sprintf
           "referenced OG image '/%s' does not exist in static assets"
           (Rel_path.to_string img_path))
    else if not (has_image_extension img_path)
    then
      add
        ~field:"ogImagePath"
        (sprintf
           "referenced OG image '/%s' does not have a supported image extension"
           (Rel_path.to_string img_path)));
  (* Validate every link, image, and autolink destination verbatim (without stripping
     leading/trailing whitespace, which Cmarkit percent-encodes in the emitted URL). *)
  List.iter (Markdown.links article.body) ~f:(fun { target; line; is_image } ->
    let field = if is_image then "image" else "link" in
    if String.is_empty target
    then add ~line ~field "empty link destination"
    else if
      Char.is_whitespace target.[0]
      || Char.is_whitespace target.[String.length target - 1]
    then
      add
        ~line
        ~field
        (sprintf "destination contains leading or trailing whitespace: %S" target)
    else (
      match classify_target ~site_origin ~is_image target with
      | Allowed_external -> ()
      | Unsafe_scheme scheme ->
        add
          ~line
          ~field
          (sprintf "unsafe or unsupported URI scheme '%s' in %S" scheme target)
      | Invalid_external_url reason ->
        add ~line ~field (sprintf "invalid URL %S: %s" target reason)
      | Internal_relative internal_target ->
        let raw_path, frag_opt = split_fragment internal_target in
        let decoded_frag_res =
          match frag_opt with
          | None -> Ok None
          | Some "" -> Error "empty fragment"
          | Some frag ->
            (match validate_pct_encoding frag with
             | Error _ -> Error "malformed percent-encoding in fragment"
             | Ok () -> Ok (Some (Uri.pct_decode frag)))
        in
        if String.is_empty raw_path
        then
          if is_image
          then
            add
              ~line
              ~field
              (sprintf "image destination cannot be a bare fragment: %S" target)
          else (
            match decoded_frag_res with
            | Error msg -> add ~line ~field (sprintf "%s in %S" msg target)
            | Ok None -> add ~line ~field "empty link destination"
            | Ok (Some frag) ->
              if not (Set.mem self_anchors frag)
              then
                add
                  ~line
                  ~field
                  (sprintf "unknown fragment '#%s' in current article" frag))
        else (
          match candidate_rel_paths ~current_slug:article.slug raw_path with
          | Error err -> add ~line ~field (Error.to_string_hum err)
          | Ok candidates ->
            if is_image
            then (
              match List.find candidates ~f:(Set.mem asset_paths) with
              | None ->
                add ~line ~field (sprintf "unknown internal image asset %S" target)
              | Some matched_asset ->
                if not (has_image_extension matched_asset)
                then
                  add
                    ~line
                    ~field
                    (sprintf
                       "image destination %S does not reference an image asset"
                       target);
                (match decoded_frag_res with
                 | Error msg -> add ~line ~field (sprintf "%s in %S" msg target)
                 | Ok _ -> ()))
            else (
              let matched_generated = List.find candidates ~f:(Set.mem generated_paths) in
              let matched_asset = List.find candidates ~f:(Set.mem asset_paths) in
              let matched_ignored = List.exists candidates ~f:(Set.mem ignored_paths) in
              match matched_generated, matched_asset with
              | Some matched_path, _ ->
                (match decoded_frag_res with
                 | Error msg -> add ~line ~field (sprintf "%s in %S" msg target)
                 | Ok None -> ()
                 | Ok (Some frag) ->
                   let anchors =
                     Map.find page_anchors matched_path
                     |> Option.value ~default:String.Set.empty
                   in
                   if not (Set.mem anchors frag)
                   then
                     add
                       ~line
                       ~field
                       (sprintf "unknown fragment '#%s' in destination %S" frag target))
              | None, Some _ ->
                (match decoded_frag_res with
                 | Error msg -> add ~line ~field (sprintf "%s in %S" msg target)
                 | Ok _ -> ())
              | None, None ->
                if not matched_ignored
                then add ~line ~field (sprintf "unknown internal destination %S" target)))));
  List.rev !diags
;;

let check
      ~base_url
      ~articles
      ~generated_paths
      ~asset_paths
      ~page_anchors
      ~article_base_anchors
      ~ignored_paths
  =
  let site_origin = origin_of_base_url base_url in
  articles
  |> List.concat_map ~f:(fun article ->
    check_article
      ~site_origin
      ~generated_paths
      ~asset_paths
      ~page_anchors
      ~article_base_anchors
      ~ignored_paths
      article)
  |> Diagnostic.sort
;;
