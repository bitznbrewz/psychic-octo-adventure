open! Core

let rel_path_exn s = Rel_path.of_string s |> Or_error.ok_exn
let css_path = rel_path_exn "css/site.css"
let theme_js_path = rel_path_exn "js/theme.js"
let orrery_js_path = rel_path_exn "js/orrery.js"
let favicon_svg_path = rel_path_exn "favicon.svg"
let favicon_ico_path = rel_path_exn "favicon.ico"

let required_assets =
  [ css_path; theme_js_path; orrery_js_path; favicon_svg_path; favicon_ico_path ]
;;

let page_shell_ids = String.Set.of_list [ "main"; "theme-toggle" ]

let home_page_ids =
  String.Set.of_list [ "main"; "theme-toggle"; "orrery-canvas"; "orrery-portal" ]
;;

let css_route = Route.Static css_path
let theme_js_route = Route.Static theme_js_path
let orrery_js_route = Route.Static orrery_js_path
let favicon_svg_route = Route.Static favicon_svg_path
let favicon_ico_route = Route.Static favicon_ico_path

let format_date (date : Date.t) =
  let month =
    match Date.month date with
    | Month.Jan -> "Jan"
    | Feb -> "Feb"
    | Mar -> "Mar"
    | Apr -> "Apr"
    | May -> "May"
    | Jun -> "Jun"
    | Jul -> "Jul"
    | Aug -> "Aug"
    | Sep -> "Sep"
    | Oct -> "Oct"
    | Nov -> "Nov"
    | Dec -> "Dec"
  in
  sprintf "%s %d, %d" month (Date.day date) (Date.year date)
;;

let iso_date (date : Date.t) = Date.to_string date

let nav_link ~active ~href label =
  let open Html in
  let attrs = if active then [ class_ "nav-link active" ] else [ class_ "nav-link" ] in
  a ~href ~attrs [ text label ]
;;

let social_links config =
  let open Html in
  let github =
    Option.map (Config.github_url config) ~f:(fun url ->
      a
        ~href:(Route.External url)
        ~attrs:(class_ "social-link" :: aria_label "GitHub" :: target_blank)
        [ text "GitHub" ])
  in
  let x =
    Option.map (Config.x_url config) ~f:(fun url ->
      a
        ~href:(Route.External url)
        ~attrs:(class_ "social-link" :: aria_label "X" :: target_blank)
        [ text "X" ])
  in
  List.filter_opt [ github; x ]
;;

let site_header ~config ~active_route =
  let open Html in
  header
    ~attrs:[ class_ "site-header" ]
    [ a
        ~href:(Route.Fragment "main")
        ~attrs:[ class_ "skip-link" ]
        [ text "Skip to content" ]
    ; nav
        ~attrs:[ class_ "site-nav"; aria_label "Primary" ]
        [ nav_link ~active:(Route.equal active_route Route.Home) ~href:Route.Home "Home"
        ; nav_link
            ~active:(Route.equal active_route Route.Blog_index)
            ~href:Route.Blog_index
            "Blog"
        ; nav_link
            ~active:(Route.equal active_route Route.Tags_index)
            ~href:Route.Tags_index
            "Tags"
        ; nav_link ~active:false ~href:Route.Rss "RSS"
        ]
    ; div
        ~attrs:[ class_ "header-actions" ]
        (social_links config
         @ [ button
               ~attrs:
                 [ id "theme-toggle"
                 ; class_ "theme-toggle"
                 ; type_ "button"
                 ; aria_label "Toggle dark mode"
                 ]
               [ span ~attrs:[ class_ "theme-toggle-thumb" ] [] ]
           ])
    ]
;;

let site_footer ~config =
  let open Html in
  let author = String.lowercase (Config.author config) in
  footer
    ~attrs:[ class_ "site-footer" ]
    [ p [ text (sprintf "%s · built with OCaml" author) ] ]
;;

let page_shell
      ?(body_class = "")
      ?(extra_head = [])
      ~config
      ~page_title
      ~page_description
      ~canonical_url
      ~og_type
      ~og_image
      ~active_route
      content_nodes
  =
  let open Html in
  let og_image_meta =
    match og_image with
    | None -> empty
    | Some rel_path ->
      let url =
        Route.to_canonical_url ~base_url:(Config.base_url config) (Route.Static rel_path)
      in
      meta [ property "og:image"; content url ]
  in
  let body_attrs = if String.is_empty body_class then [] else [ class_ body_class ] in
  html
    ~attrs:[ lang "en" ]
    [ head
        ([ meta [ charset "utf-8" ]
         ; meta [ name "viewport"; content "width=device-width, initial-scale=1" ]
         ; title page_title
         ; meta [ name "description"; content page_description ]
         ; link_canonical ~url:canonical_url
         ; meta [ property "og:title"; content page_title ]
         ; meta [ property "og:description"; content page_description ]
         ; meta [ property "og:type"; content og_type ]
         ; meta [ property "og:url"; content canonical_url ]
         ; og_image_meta
         ; link ~href:favicon_svg_route [ rel "icon"; type_ "image/svg+xml" ]
         ; link ~href:favicon_ico_route [ rel "icon"; type_ "image/x-icon" ]
         ; link
             ~href:Route.Rss
             [ rel "alternate"
             ; type_ "application/rss+xml"
             ; title_attr (Config.title config)
             ]
         ; link ~href:css_route [ rel "stylesheet" ]
         ; inline_theme_bootstrap_script ()
         ; script_src ~src:theme_js_route ~attrs:[ defer ] ()
         ]
         @ extra_head)
    ; body
        ~attrs:body_attrs
        [ div
            ~attrs:[ class_ "layout" ]
            [ site_header ~config ~active_route
            ; main ~attrs:[ id "main"; class_ "site-main" ] content_nodes
            ; site_footer ~config
            ]
        ]
    ]
;;

let render_tag_pills tags =
  let open Html in
  if List.is_empty tags
  then empty
  else
    div
      ~attrs:[ class_ "tag-list" ]
      (List.map tags ~f:(fun tag ->
         a
           ~href:(Route.Tag tag)
           ~attrs:[ class_ "tag-pill" ]
           [ text ("#" ^ Tag.to_string tag) ]))
;;

let post_list_item (post : Post.t) =
  let open Html in
  let link_node =
    match post.content with
    | Post.Article _ ->
      a
        ~href:(Post.destination post)
        ~attrs:[ class_ "entry-link" ]
        [ text (Post.title post) ]
    | Post.External _ ->
      a
        ~href:(Post.destination post)
        ~attrs:(class_ "entry-link external-link" :: target_blank)
        [ text (Post.title post)
        ; span
            ~attrs:[ class_ "external-indicator"; aria_label "External link" ]
            [ text " ↗" ]
        ]
  in
  li
    ~attrs:[ class_ "entry-row" ]
    [ div ~attrs:[ class_ "entry-title" ] [ link_node; render_tag_pills (Post.tags post) ]
    ; time
        ~datetime:(iso_date (Post.date post))
        ~attrs:[ class_ "entry-date" ]
        [ text (format_date (Post.date post)) ]
    ]
;;

let home_page ~config =
  let open Html in
  page_shell
    ~body_class:"home-page"
    ~extra_head:[ script_src ~src:orrery_js_route ~attrs:[ defer ] () ]
    ~config
    ~page_title:(Config.title config)
    ~page_description:(Config.description config)
    ~canonical_url:(Route.to_canonical_url ~base_url:(Config.base_url config) Route.Home)
    ~og_type:"website"
    ~og_image:None
    ~active_route:Route.Home
    [ section
        ~attrs:[ class_ "orrery-stage"; aria_label "Interactive celestial orrery" ]
        [ canvas
            ~attrs:[ id "orrery-canvas"; class_ "orrery-canvas"; aria_hidden true ]
            []
        ; a
            ~href:Route.Blog_index
            ~attrs:
              [ id "orrery-portal"; class_ "orrery-portal"; aria_label "Enter the blog" ]
            [ span ~attrs:[ class_ "orrery-portal-label" ] [ text "blog" ] ]
        ]
    ]
;;

let blog_index_page ~config ~site =
  let open Html in
  let posts = Site.published_posts site in
  let body_node =
    if List.is_empty posts
    then p ~attrs:[ class_ "muted" ] [ text "No published posts yet." ]
    else ul ~attrs:[ class_ "entry-list" ] (List.map posts ~f:post_list_item)
  in
  page_shell
    ~config
    ~page_title:(sprintf "Blog | %s" (Config.title config))
    ~page_description:(Config.description config)
    ~canonical_url:
      (Route.to_canonical_url ~base_url:(Config.base_url config) Route.Blog_index)
    ~og_type:"website"
    ~og_image:None
    ~active_route:Route.Blog_index
    [ section [ h1 [ text "Blog" ]; body_node ] ]
;;

let article_page ~config ~(metadata : Post.metadata) ~(article : Post.article) =
  let post_article = article in
  let open Html in
  let canonical_url =
    match post_article.canonical_url with
    | Some url -> External_url.to_string url
    | None -> Route.article_permalink ~base_url:(Config.base_url config) metadata.slug
  in
  let description =
    Option.value post_article.description ~default:(Config.description config)
  in
  page_shell
    ~config
    ~page_title:(sprintf "%s | %s" metadata.title (Config.title config))
    ~page_description:description
    ~canonical_url
    ~og_type:"article"
    ~og_image:post_article.og_image
    ~active_route:Route.Blog_index
    [ article
        ~attrs:[ class_ "prose-article" ]
        [ header
            ~attrs:[ class_ "article-header" ]
            [ h1 [ text metadata.title ]
            ; div
                ~attrs:[ class_ "article-meta" ]
                [ time
                    ~datetime:(iso_date metadata.date)
                    ~attrs:[ class_ "article-date" ]
                    [ text (format_date metadata.date) ]
                ; render_tag_pills metadata.tags
                ]
            ]
        ; div ~attrs:[ class_ "prose" ] [ of_markdown post_article.body ]
        ]
    ]
;;

let tags_index_page ~config ~site =
  let open Html in
  let tags = Site.tags site in
  let body_node =
    if List.is_empty tags
    then p ~attrs:[ class_ "muted" ] [ text "No tagged posts yet." ]
    else
      ul
        ~attrs:[ class_ "tag-directory" ]
        (List.map tags ~f:(fun (tag, posts) ->
           let count = List.length posts in
           let label = if count = 1 then "1 post" else sprintf "%d posts" count in
           li
             [ a
                 ~href:(Route.Tag tag)
                 ~attrs:[ class_ "tag-pill tag-pill-large" ]
                 [ text ("#" ^ Tag.to_string tag)
                 ; span ~attrs:[ class_ "tag-count" ] [ text label ]
                 ]
             ]))
  in
  page_shell
    ~config
    ~page_title:(sprintf "Tags | %s" (Config.title config))
    ~page_description:"Topics and tags."
    ~canonical_url:
      (Route.to_canonical_url ~base_url:(Config.base_url config) Route.Tags_index)
    ~og_type:"website"
    ~og_image:None
    ~active_route:Route.Tags_index
    [ section [ h1 [ text "Tags" ]; body_node ] ]
;;

let tag_page ~config ~tag ~posts =
  let open Html in
  let tag_str = Tag.to_string tag in
  page_shell
    ~config
    ~page_title:(sprintf "#%s | %s" tag_str (Config.title config))
    ~page_description:(sprintf "Posts tagged #%s." tag_str)
    ~canonical_url:
      (Route.to_canonical_url ~base_url:(Config.base_url config) (Route.Tag tag))
    ~og_type:"website"
    ~og_image:None
    ~active_route:Route.Tags_index
    [ section
        [ h1 [ text ("#" ^ tag_str) ]
        ; p ~attrs:[ class_ "muted" ] [ a ~href:Route.Tags_index [ text "← All tags" ] ]
        ; ul ~attrs:[ class_ "entry-list" ] (List.map posts ~f:post_list_item)
        ]
    ]
;;

let not_found_page ~config =
  let open Html in
  page_shell
    ~config
    ~page_title:(sprintf "Not Found | %s" (Config.title config))
    ~page_description:"Page not found."
    ~canonical_url:(Route.to_canonical_url ~base_url:(Config.base_url config) Route.Home)
    ~og_type:"website"
    ~og_image:None
    ~active_route:Route.Home
    [ section
        ~attrs:[ class_ "not-found" ]
        [ h1 [ text "404 — Page not found" ]
        ; p [ text "That link doesn't lead anywhere on this site." ]
        ; p [ a ~href:Route.Home [ text "Return home" ] ]
        ]
    ]
;;
