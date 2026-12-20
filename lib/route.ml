open! Core

type t =
  | Home
  | Blog_index
  | Article of Slug.t
  | Tags_index
  | Tag of Tag.t
  | Rss
  | Static of Rel_path.t
  | Fragment of string
  | External of External_url.t
[@@deriving compare, equal, sexp_of]

let encode_rel_path_href rel_path =
  Rel_path.segments rel_path
  |> List.map ~f:(fun seg -> Uri.pct_encode ~component:`Path seg)
  |> String.concat ~sep:"/"
  |> ( ^ ) "/"
;;

let to_href = function
  | Home -> "/"
  | Blog_index -> "/blog/"
  | Article slug -> sprintf "/blog/%s/" (Slug.to_string slug)
  | Tags_index -> "/tags/"
  | Tag tag -> sprintf "/tags/%s/" (Tag.to_string tag)
  | Rss -> "/rss.xml"
  | Static rel_path -> encode_rel_path_href rel_path
  | Fragment id -> "#" ^ Uri.pct_encode ~component:`Fragment id
  | External url -> External_url.to_string url
;;

let to_canonical_url ~base_url t =
  let origin = External_url.to_string_no_trailing_slash base_url in
  match t with
  | External url -> External_url.to_string url
  | Fragment id -> origin ^ "/#" ^ Uri.pct_encode ~component:`Fragment id
  | Home | Blog_index | Article _ | Tags_index | Tag _ | Rss | Static _ ->
    origin ^ to_href t
;;

let article_permalink ~base_url slug =
  sprintf
    "%s/blog/%s"
    (External_url.to_string_no_trailing_slash base_url)
    (Slug.to_string slug)
;;

let to_output_path = function
  | Home -> Some (Rel_path.of_string "index.html" |> Or_error.ok_exn)
  | Blog_index -> Some (Rel_path.of_string "blog/index.html" |> Or_error.ok_exn)
  | Article slug ->
    Some
      (Rel_path.of_segments [ "blog"; Slug.to_string slug; "index.html" ]
       |> Or_error.ok_exn)
  | Tags_index -> Some (Rel_path.of_string "tags/index.html" |> Or_error.ok_exn)
  | Tag tag ->
    Some
      (Rel_path.of_segments [ "tags"; Tag.to_string tag; "index.html" ] |> Or_error.ok_exn)
  | Rss -> Some (Rel_path.of_string "rss.xml" |> Or_error.ok_exn)
  | Static rel_path -> Some rel_path
  | Fragment _ | External _ -> None
;;
