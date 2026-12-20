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

let to_href = function
  | Home -> "/"
  | Blog_index -> "/blog/"
  | Article slug -> sprintf "/blog/%s/" (Slug.to_string slug)
  | Tags_index -> "/tags/"
  | Tag tag -> sprintf "/tags/%s/" (Tag.to_string tag)
  | Rss -> "/rss.xml"
  | Static rel_path -> "/" ^ Rel_path.to_string rel_path
  | Fragment id -> "#" ^ id
  | External url -> External_url.to_string url
;;

let to_canonical_url ~base_url t =
  let base_uri = External_url.to_uri base_url in
  match t with
  | External url -> External_url.to_string url
  | Fragment id ->
    Uri.with_fragment (Uri.with_path base_uri "/") (Some id) |> Uri.to_string
  | Home | Blog_index | Article _ | Tags_index | Tag _ | Rss | Static _ ->
    Uri.with_path base_uri (to_href t) |> Uri.to_string
;;

let article_permalink ~base_url slug =
  let base_uri = External_url.to_uri base_url in
  Uri.with_path base_uri (sprintf "/blog/%s" (Slug.to_string slug)) |> Uri.to_string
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
