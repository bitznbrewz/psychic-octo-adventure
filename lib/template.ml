open! Core

let css_route = Route.Static (Rel_path.of_string "css/site.css" |> Or_error.ok_exn)
let theme_js_route = Route.Static (Rel_path.of_string "js/theme.js" |> Or_error.ok_exn)
let orrery_js_route = Route.Static (Rel_path.of_string "js/orrery.js" |> Or_error.ok_exn)
let favicon_svg_route = Route.Static (Rel_path.of_string "favicon.svg" |> Or_error.ok_exn)
let favicon_ico_route = Route.Static (Rel_path.of_string "favicon.ico" |> Or_error.ok_exn)

let theme_bootstrap_js =
  {|(function(){try{var s=localStorage.getItem("theme");var d=s==="dark"||(!s&&window.matchMedia("(prefers-color-scheme: dark)").matches);if(d){document.documentElement.classList.add("dark");}}catch(_){}})();|}
;;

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
             ; attr "title" (Config.title config)
             ]
         ; link ~href:css_route [ rel "stylesheet" ]
         ; script_inline theme_bootstrap_js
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
    [ div ~attrs:[ class_ "entry-title" ] [ link_node ]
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
            ~attrs:
              [ id "orrery-canvas"; class_ "orrery-canvas"; attr "aria-hidden" "true" ]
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
            ; time
                ~datetime:(iso_date metadata.date)
                ~attrs:[ class_ "article-date" ]
                [ text (format_date metadata.date) ]
            ]
        ; div ~attrs:[ class_ "prose" ] [ of_markdown post_article.body ]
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
