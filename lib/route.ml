open! Core

type t =
  | Home
  | Blog_index
  | Article of Slug.t
  | Rss
  | Static of Rel_path.t
  | Fragment of string
  | External of External_url.t
[@@deriving compare, equal, sexp_of]

let to_href = function
  | Home -> "/"
  | Blog_index -> "/blog/"
  | Article slug -> sprintf "/blog/%s/" (Slug.to_string slug)
  | Rss -> "/rss.xml"
  | Static rel_path -> "/" ^ Rel_path.to_string rel_path
  | Fragment id -> "#" ^ id
  | External url -> External_url.to_string url
;;

let to_canonical_url ~base_url t =
  match t with
  | External url -> External_url.to_string url
  | Home | Blog_index | Article _ | Rss | Static _ | Fragment _ ->
    External_url.to_string_no_trailing_slash base_url ^ to_href t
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
  | Rss -> Some (Rel_path.of_string "rss.xml" |> Or_error.ok_exn)
  | Static rel_path -> Some rel_path
  | Fragment _ | External _ -> None
;;
