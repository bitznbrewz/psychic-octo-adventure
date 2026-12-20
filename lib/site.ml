open! Core

type t =
  { published_posts : Post.t list
  ; articles : (Post.metadata * Post.article) list
  }

let check_unique_slugs slugs =
  let duplicates =
    List.fold slugs ~init:(Slug.Set.empty, Slug.Set.empty) ~f:(fun (seen, dups) slug ->
      if Set.mem seen slug then seen, Set.add dups slug else Set.add seen slug, dups)
    |> snd
    |> Set.to_list
  in
  if List.is_empty duplicates
  then Ok ()
  else
    Or_error.error_s [%message "duplicate blog slugs detected" (duplicates : Slug.t list)]
;;

let create ?(include_drafts = false) ~posts () =
  let open Or_error.Let_syntax in
  let%map () = check_unique_slugs (List.map posts ~f:Post.slug) in
  let published_posts =
    posts
    |> List.filter ~f:(fun post -> include_drafts || not (Post.draft post))
    |> List.sort ~compare:Post.compare_newest_first
  in
  let articles =
    List.filter_map published_posts ~f:(fun post ->
      match post.content with
      | Post.Article article -> Some (post.metadata, article)
      | Post.External _ -> None)
  in
  { published_posts; articles }
;;

let published_posts t = t.published_posts
let articles t = t.articles
