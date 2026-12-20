open! Core

type summary =
  { published_posts : int
  ; article_pages : int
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
  let missing =
    List.filter Template.required_assets ~f:(fun req -> not (Set.mem present req))
  in
  if List.is_empty missing
  then Ok ()
  else
    Or_error.error_s
      [%message "missing required template assets" (missing : Rel_path.t list)]
;;

let plan ?(include_drafts = false) ~config ~sources ~assets () =
  let open Or_error.Let_syntax in
  let%bind posts = List.map sources ~f:Post.of_source |> Or_error.combine_errors
  and () = check_required_assets assets in
  let%bind site = Site.create ~include_drafts ~posts () in
  let article_artifacts =
    List.map (Site.articles site) ~f:(fun (metadata, article) ->
      let path = route_output_path_exn (Route.Article metadata.slug) in
      generated_html path (Template.article_page ~config ~metadata ~article))
  in
  let generated =
    [ generated_html (route_output_path_exn Route.Home) (Template.home_page ~config)
    ; generated_html
        (route_output_path_exn Route.Blog_index)
        (Template.blog_index_page ~config ~site)
    ; generated_html (rel_path_exn "404.html") (Template.not_found_page ~config)
    ; Artifact.Generated
        { path = route_output_path_exn Route.Rss
        ; contents = Feed.render_rss2 ~config ~site
        }
    ; Artifact.Generated { path = rel_path_exn ".nojekyll"; contents = "" }
    ]
    @ article_artifacts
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
  let%map () = Artifact.check_unique_destinations artifacts in
  let summary =
    { published_posts = List.length (Site.published_posts site)
    ; article_pages = List.length (Site.articles site)
    ; generated_files = List.length generated
    ; copied_assets = List.length copied
    }
  in
  { artifacts; summary }
;;
