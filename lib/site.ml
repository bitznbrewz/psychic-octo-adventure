open! Core

type t =
  { published_posts : Post.t list
  ; articles : (Post.metadata * Post.article) list
  ; articles_by_slug : (Post.metadata * Post.article) Slug.Map.t
  ; tags : (Tag.t * Post.t list) list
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

let build_tag_index published_posts =
  let by_tag =
    List.fold published_posts ~init:Tag.Map.empty ~f:(fun acc post ->
      List.fold (Post.tags post) ~init:acc ~f:(fun acc tag ->
        Map.add_multi acc ~key:tag ~data:post))
  in
  Map.to_alist by_tag
  |> List.map ~f:(fun (tag, posts) ->
    tag, List.sort posts ~compare:Post.compare_newest_first)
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
  let articles_by_slug =
    List.map articles ~f:(fun ((meta, _) as entry) -> meta.slug, entry)
    |> Slug.Map.of_alist_exn
  in
  let tags = build_tag_index published_posts in
  { published_posts; articles; articles_by_slug; tags }
;;

let published_posts t = t.published_posts
let articles t = t.articles
let find_article t slug = Map.find t.articles_by_slug slug
let tags t = t.tags
