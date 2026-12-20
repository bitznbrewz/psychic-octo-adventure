open! Core

let format_rfc2822_midnight_utc (date : Date.t) =
  let dow =
    match Date.day_of_week date with
    | Day_of_week.Sun -> "Sun"
    | Mon -> "Mon"
    | Tue -> "Tue"
    | Wed -> "Wed"
    | Thu -> "Thu"
    | Fri -> "Fri"
    | Sat -> "Sat"
  in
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
  sprintf "%s, %02d %s %04d 00:00:00 GMT" dow (Date.day date) month (Date.year date)
;;

let tag name ?(attrs = []) children =
  `El ((("", name), List.map attrs ~f:(fun (k, v) -> ("", k), v)), children)
;;

let text_tag name value = tag name [ `Data value ]

let item_of_post ~base_url (post : Post.t) =
  let link, description_opt =
    match post.content with
    | Post.Article article ->
      Route.article_permalink ~base_url post.metadata.slug, article.description
    | Post.External url -> External_url.to_string url, None
  in
  let fields =
    [ Some (text_tag "title" post.metadata.title)
    ; Some (text_tag "link" link)
    ; Some (tag "guid" ~attrs:[ "isPermaLink", "true" ] [ `Data link ])
    ; Option.map description_opt ~f:(text_tag "description")
    ; Some (text_tag "pubDate" (format_rfc2822_midnight_utc post.metadata.date))
    ]
    |> List.filter_opt
  in
  tag "item" fields
;;

let render_rss2 ~config ~site =
  let base_url = Config.base_url config in
  let site_link = External_url.to_string_no_trailing_slash base_url in
  let items = List.map (Site.published_posts site) ~f:(item_of_post ~base_url) in
  let channel =
    tag
      "channel"
      ([ text_tag "title" (Config.title config)
       ; text_tag "description" (Config.description config)
       ; text_tag "link" site_link
       ]
       @ items)
  in
  let rss = tag "rss" ~attrs:[ "version", "2.0" ] [ channel ] in
  let buf = Buffer.create 1024 in
  let output = Xmlm.make_output ~decl:true ~indent:None (`Buffer buf) in
  let frag = function
    | `El (tag, children) -> `El (tag, children)
    | `Data s -> `Data s
  in
  Xmlm.output_doc_tree frag output (None, rss);
  Buffer.add_char buf '\n';
  Buffer.contents buf
;;
