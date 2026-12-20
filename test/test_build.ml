open! Core

let sample_config =
  Bitz.Config.of_sexp_string
    {|((title "What the Bitz")
       (description "Periodic word soup")
       (base_url "https://bitznbrewz.xyz")
       (author "Bitznbrewz")
       (github_url "https://github.com/bitznbrewz"))|}
  |> Or_error.ok_exn
;;

let%expect_test
    "build plan excludes drafts, skips external article pages, and rejects collisions"
  =
  let sources =
    [ { Bitz.Source.path =
          Bitz.Rel_path.of_string "content/blog/the_struggle.md" |> Or_error.ok_exn
      ; slug_raw = "the_struggle"
      ; contents =
          {|---
external: false
title: "Published Essay"
description: "Desc"
date: 2023-11-12
draft: false
---
# Heading
|}
      }
    ; { Bitz.Source.path =
          Bitz.Rel_path.of_string "content/blog/draft_post.md" |> Or_error.ok_exn
      ; slug_raw = "draft_post"
      ; contents =
          {|---
external: false
title: "Draft Essay"
date: 2025-01-01
draft: true
---
Draft
|}
      }
    ; { Bitz.Source.path =
          Bitz.Rel_path.of_string "content/blog/ext_post.md" |> Or_error.ok_exn
      ; slug_raw = "ext_post"
      ; contents =
          {|---
external: true
title: "External Link"
url: https://example.com/ext
date: 2024-05-01
draft: false
---
|}
      }
    ]
  in
  let assets =
    [ { Bitz.Source.Asset.source_path = "public/css/site.css"
      ; output_path = Bitz.Rel_path.of_string "css/site.css" |> Or_error.ok_exn
      }
    ]
  in
  let plan =
    Bitz.Build.plan ~config:sample_config ~sources ~assets () |> Or_error.ok_exn
  in
  let manifest = List.map plan.artifacts ~f:Bitz.Artifact.destination in
  print_s [%message (plan.summary : Bitz.Build.summary) (manifest : Bitz.Rel_path.t list)];
  let colliding_assets =
    { Bitz.Source.Asset.source_path = "public/rss.xml"
    ; output_path = Bitz.Rel_path.of_string "rss.xml" |> Or_error.ok_exn
    }
    :: assets
  in
  let collision_result =
    Bitz.Build.plan ~config:sample_config ~sources ~assets:colliding_assets ()
    |> Or_error.map ~f:(fun _ -> ())
  in
  print_s [%message (collision_result : unit Or_error.t)];
  [%expect
    {|
    ((plan.summary
      ((published_posts 2) (article_pages 1) (generated_files 6)
       (copied_assets 1)))
     (manifest
      (.nojekyll 404.html blog/index.html blog/the_struggle/index.html
       css/site.css index.html rss.xml)))
    (collision_result
     (Error ("output path collision detected" (duplicates (rss.xml)))))
    |}]
;;

let%expect_test
    "homepage renders orrery portal to /blog/ and lowercase footer except OCaml"
  =
  let html = Bitz.Template.home_page ~config:sample_config |> Bitz.Html.render_document in
  let has_canvas = String.is_substring html ~substring:{|id="orrery-canvas"|} in
  let has_orrery_js = String.is_substring html ~substring:{|src="/js/orrery.js"|} in
  let has_blog_portal =
    String.is_substring
      html
      ~substring:
        {|<a href="/blog/" id="orrery-portal" class="orrery-portal" aria-label="Enter the blog"><span class="orrery-portal-label">blog</span></a>|}
  in
  let has_footer = String.is_substring html ~substring:"bitznbrewz · built with OCaml" in
  let has_projects = String.is_substring (String.lowercase html) ~substring:"projects" in
  print_s
    [%message
      (has_canvas : bool)
        (has_orrery_js : bool)
        (has_blog_portal : bool)
        (has_footer : bool)
        (has_projects : bool)];
  [%expect
    {|
    ((has_canvas true) (has_orrery_js true) (has_blog_portal true)
     (has_footer true) (has_projects false))
    |}]
;;
