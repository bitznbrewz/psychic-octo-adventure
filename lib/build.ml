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

(* Detects duplicate slugs across ALL sources that have a valid slug, even if one of the
   sources failed frontmatter or custom-block validation. Returns the diagnostics and the
   set of ambiguous slugs. *)
let check_slug_duplicates (analyzed : Post.analyzed list) =
  let diags_rev, ambiguous, _seen =
    List.fold
      analyzed
      ~init:([], Slug.Set.empty, Slug.Map.empty)
      ~f:(fun (diags_acc, ambig_acc, seen) item ->
        match item.slug with
        | None -> diags_acc, ambig_acc, seen
        | Some slug ->
          (match Map.find seen slug with
           | None -> diags_acc, ambig_acc, Map.set seen ~key:slug ~data:item.source_path
           | Some first_path ->
             let diag =
               Diagnostic.create
                 ~path:item.source_path
                 ~field:"slug"
                 (sprintf
                    "duplicate slug '%s' (conflicts with %s)"
                    (Slug.to_string slug)
                    (Rel_path.to_string first_path))
             in
             diag :: diags_acc, Set.add ambig_acc slug, seen))
  in
  List.rev diags_rev, ambiguous
;;

(* Selects one post per slug for partial site construction, preferring publishable posts
   over drafts so an earlier colliding draft never hides a later published article's own
   broken links. *)
let dedup_posts_preferring_publishable ~include_drafts posts =
  let is_publishable p = include_drafts || not (Post.draft p) in
  let by_slug =
    List.fold posts ~init:Slug.Map.empty ~f:(fun acc post ->
      let slug = Post.slug post in
      match Map.find acc slug with
      | None -> Map.set acc ~key:slug ~data:post
      | Some existing ->
        if (not (is_publishable existing)) && is_publishable post
        then Map.set acc ~key:slug ~data:post
        else acc)
  in
  Map.data by_slug
;;

let plan_with_diagnostics ?(include_drafts = false) ~config ~sources ~assets () =
  (* 1. Analyze every source, keeping partial metadata, independently link-checkable
        article data, and extracted links even when unrelated fields or custom blocks
        failed validation. *)
  let sorted_sources =
    List.sort sources ~compare:(fun (a : Source.t) (b : Source.t) ->
      Rel_path.compare a.path b.path)
  in
  let analyzed = List.map sorted_sources ~f:Post.analyze_source in
  let parse_diags = List.concat_map analyzed ~f:(fun item -> item.diagnostics) in
  let slug_diags, ambiguous_slugs = check_slug_duplicates analyzed in
  let asset_diags = check_required_assets assets in
  (* 2. Track article paths that cannot be indexed cleanly (ambiguous duplicate slugs, or
        failed non-external posts whose body/visibility could not be analyzed) so valid
        posts linking to them do not emit misleading cascading "unknown destination"
        errors. Non-ambiguous checkable articles ARE indexed directly below so links and
        fragment checks against them remain active even on partial metadata errors. *)
  let ignored_paths =
    List.fold analyzed ~init:Rel_path.Set.empty ~f:(fun acc item ->
      match item.slug with
      | None -> acc
      | Some slug ->
        let is_ambiguous = Set.mem ambiguous_slugs slug in
        let is_uncheckable_failed_article =
          Option.is_none item.post
          && Option.is_none item.checkable_article
          && (not (Option.equal Bool.equal item.is_external (Some true)))
          && (include_drafts || not (Option.value item.draft ~default:false))
        in
        if is_ambiguous || is_uncheckable_failed_article
        then Set.add acc (route_output_path_exn (Route.Article slug))
        else acc)
  in
  (* 3. Build partial site for rendering and collect ALL independently checkable
        publishable articles (including articles that had metadata/block errors!). *)
  let all_valid_posts = List.filter_map analyzed ~f:(fun item -> item.post) in
  let deduped_posts =
    dedup_posts_preferring_publishable ~include_drafts all_valid_posts
  in
  let site = Site.create ~include_drafts ~posts:deduped_posts () |> Or_error.ok_exn in
  let articles_to_check =
    analyzed
    |> List.filter_map ~f:(fun item -> item.checkable_article)
    |> List.filter ~f:(fun (art : Post.checkable_article) ->
      include_drafts || not art.draft)
  in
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
  let home_path = route_output_path_exn Route.Home in
  let blog_index_path = route_output_path_exn Route.Blog_index in
  let tags_index_path = route_output_path_exn Route.Tags_index in
  let not_found_path = rel_path_exn "404.html" in
  let rss_path = route_output_path_exn Route.Rss in
  let nojekyll_path = rel_path_exn ".nojekyll" in
  let generated =
    [ generated_html home_path (Template.home_page ~config)
    ; generated_html blog_index_path (Template.blog_index_page ~config ~site)
    ; generated_html tags_index_path (Template.tags_index_page ~config ~site)
    ; generated_html not_found_path (Template.not_found_page ~config)
    ; Artifact.Generated { path = rss_path; contents = Feed.render_rss2 ~config ~site }
    ; Artifact.Generated { path = nojekyll_path; contents = "" }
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
  let asset_paths = List.map copied ~f:Artifact.destination |> Rel_path.Set.of_list in
  (* Build validation destination & anchor indexes from all generated pages PLUS
     non-ambiguous checkable articles and parsed publishable tags, so partial metadata
     failures neither hide fragment errors nor emit spurious unknown-tag errors. *)
  let base_page_anchors =
    Rel_path.Map.of_alist_exn
      [ home_path, Template.home_page_ids
      ; blog_index_path, Template.page_shell_ids
      ; tags_index_path, Template.page_shell_ids
      ; not_found_path, Template.page_shell_ids
      ; rss_path, String.Set.empty
      ; nojekyll_path, String.Set.empty
      ]
  in
  let page_anchors_with_articles =
    List.fold articles_to_check ~init:base_page_anchors ~f:(fun acc art ->
      if Set.mem ambiguous_slugs art.slug
      then acc
      else (
        let path = route_output_path_exn (Route.Article art.slug) in
        let anchors = Set.union Template.page_shell_ids (Markdown.anchor_ids art.body) in
        Map.set acc ~key:path ~data:anchors))
  in
  let page_anchors =
    List.fold analyzed ~init:page_anchors_with_articles ~f:(fun acc item ->
      let is_publishable =
        include_drafts || not (Option.value item.draft ~default:false)
      in
      match is_publishable, item.tags with
      | true, Some tags ->
        List.fold tags ~init:acc ~f:(fun acc tag ->
          let path = route_output_path_exn (Route.Tag tag) in
          Map.set acc ~key:path ~data:Template.page_shell_ids)
      | _ -> acc)
  in
  let validation_generated_paths = Map.key_set page_anchors in
  (* 4. Validate output collisions & internal links/fragments *)
  let collision_diags =
    match Artifact.check_unique_destinations artifacts with
    | Ok () -> []
    | Error err -> [ Diagnostic.of_error ~field:"output" err ]
  in
  let link_diags =
    Link_check.check
      ~base_url:(Config.base_url config)
      ~articles:articles_to_check
      ~generated_paths:validation_generated_paths
      ~asset_paths
      ~page_anchors
      ~article_base_anchors:Template.page_shell_ids
      ~ignored_paths
  in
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
