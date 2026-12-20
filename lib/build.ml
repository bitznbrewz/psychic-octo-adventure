open! Core

type summary =
  { published_posts : int
  ; article_pages : int
  ; tag_pages : int
  ; generated_files : int
  ; copied_assets : int
  }
[@@deriving sexp_of]

type plan =
  { artifacts : Artifact.t list
  ; summary : summary
  }

let rel_path_exn s = Rel_path.of_string s |> Or_error.ok_exn

let generated_html path doc =
  Artifact.Generated { path; contents = Html.render_document doc }
;;

let route_output_path_exn route =
  Route.to_output_path route
  |> Option.value_exn ~message:"expected internal route to have an output path"
;;

let check_required_assets assets =
  let present =
    List.map assets ~f:(fun (asset : Source.Asset.t) -> asset.output_path)
    |> Rel_path.Set.of_list
  in
  List.filter_map Template.required_assets ~f:(fun req ->
    if Set.mem present req
    then None
    else
      Some
        (Diagnostic.create
           ~field:"assets"
           (sprintf "missing required template asset '%s'" (Rel_path.to_string req))))
;;

let deduplicate_posts_for_diagnostics posts =
  let rev_unique, rev_diags, _seen =
    List.fold
      posts
      ~init:([], [], Slug.Map.empty)
      ~f:(fun (acc_posts, acc_diags, seen) post ->
        let slug = Post.slug post in
        match Map.find seen slug with
        | None ->
          ( post :: acc_posts
          , acc_diags
          , Map.set seen ~key:slug ~data:post.metadata.source_path )
        | Some first_path ->
          let diag =
            Diagnostic.create
              ~path:post.metadata.source_path
              ~field:"slug"
              (sprintf
                 "duplicate slug '%s' (conflicts with %s)"
                 (Slug.to_string slug)
                 (Rel_path.to_string first_path))
          in
          acc_posts, diag :: acc_diags, seen)
  in
  List.rev rev_unique, List.rev rev_diags
;;

let plan_with_diagnostics ?(include_drafts = false) ~config ~sources ~assets () =
  (* 1. Parse all sources while retaining partial successes so downstream link checks still
        run on valid posts even when another post has invalid frontmatter. *)
  let sorted_sources =
    List.sort sources ~compare:(fun (a : Source.t) (b : Source.t) ->
      Rel_path.compare a.path b.path)
  in
  let parsed_posts, parse_diags =
    List.fold sorted_sources ~init:([], []) ~f:(fun (ok_acc, err_acc) src ->
      match Post.of_source_diagnostics src with
      | Ok post -> post :: ok_acc, err_acc
      | Error diags -> ok_acc, List.rev_append diags err_acc)
  in
  let parsed_posts = List.rev parsed_posts in
  let parse_diags = List.rev parse_diags in
  (* 2. Check required template assets & duplicate slugs *)
  let asset_diags = check_required_assets assets in
  let unique_posts, slug_diags = deduplicate_posts_for_diagnostics parsed_posts in
  let site = Site.create ~include_drafts ~posts:unique_posts () |> Or_error.ok_exn in
  (* 3. Generate pages & collect full output manifest *)
  let article_artifacts =
    List.map (Site.articles site) ~f:(fun (metadata, article) ->
      let path = route_output_path_exn (Route.Article metadata.slug) in
      generated_html path (Template.article_page ~config ~metadata ~article))
  in
  let tag_artifacts =
    List.map (Site.tags site) ~f:(fun (tag, posts) ->
      let path = route_output_path_exn (Route.Tag tag) in
      generated_html path (Template.tag_page ~config ~tag ~posts))
  in
  let generated =
    [ generated_html (route_output_path_exn Route.Home) (Template.home_page ~config)
    ; generated_html
        (route_output_path_exn Route.Blog_index)
        (Template.blog_index_page ~config ~site)
    ; generated_html
        (route_output_path_exn Route.Tags_index)
        (Template.tags_index_page ~config ~site)
    ; generated_html (rel_path_exn "404.html") (Template.not_found_page ~config)
    ; Artifact.Generated
        { path = route_output_path_exn Route.Rss
        ; contents = Feed.render_rss2 ~config ~site
        }
    ; Artifact.Generated { path = rel_path_exn ".nojekyll"; contents = "" }
    ]
    @ article_artifacts
    @ tag_artifacts
  in
  let copied =
    List.map assets ~f:(fun (asset : Source.Asset.t) ->
      Artifact.Copy { source_path = asset.source_path; destination = asset.output_path })
  in
  let artifacts =
    generated @ copied
    |> List.sort ~compare:(fun a b ->
      Rel_path.compare (Artifact.destination a) (Artifact.destination b))
  in
  let output_paths = List.map artifacts ~f:Artifact.destination |> Rel_path.Set.of_list in
  (* 4. Validate output collisions & internal links/fragments *)
  let collision_diags =
    match Artifact.check_unique_destinations artifacts with
    | Ok () -> []
    | Error err -> [ Diagnostic.of_error ~field:"output" err ]
  in
  let link_diags = Link_check.check ~site ~output_paths in
  let all_diags =
    parse_diags @ asset_diags @ slug_diags @ collision_diags @ link_diags
    |> Diagnostic.sort
  in
  if not (List.is_empty all_diags)
  then Error all_diags
  else (
    let summary =
      { published_posts = List.length (Site.published_posts site)
      ; article_pages = List.length (Site.articles site)
      ; tag_pages = List.length tag_artifacts
      ; generated_files = List.length generated
      ; copied_assets = List.length copied
      }
    in
    Ok { artifacts; summary })
;;

let plan ?include_drafts ~config ~sources ~assets () =
  match plan_with_diagnostics ?include_drafts ~config ~sources ~assets () with
  | Ok p -> Ok p
  | Error diags -> Error (Diagnostic.to_error diags)
;;
