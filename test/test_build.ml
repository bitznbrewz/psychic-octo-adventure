open! Core

let sample_config =
  Bitz.Config.of_sexp_string
    {|((title "bitznbrewz blog")
       (description "Periodic word soup")
       (base_url "https://bitznbrewz.xyz")
       (author "Bitznbrewz")
       (github_url "https://github.com/bitznbrewz"))|}
  |> Or_error.ok_exn
;;

let required_assets =
  List.map Bitz.Template.required_assets ~f:(fun rel_path ->
    { Bitz.Source.Asset.source_path = "public/" ^ Bitz.Rel_path.to_string rel_path
    ; output_path = rel_path
    })
;;

let sample_sources =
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
;;

let%expect_test
    "build plan enforces required assets, excludes drafts, and detects exact, \
     case-insensitive, and prefix collisions"
  =
  let plan =
    Bitz.Build.plan
      ~config:sample_config
      ~sources:sample_sources
      ~assets:required_assets
      ()
    |> Or_error.ok_exn
  in
  let manifest = List.map plan.artifacts ~f:Bitz.Artifact.destination in
  print_s [%message (plan.summary : Bitz.Build.summary) (manifest : Bitz.Rel_path.t list)];
  let check_assets extra =
    Bitz.Build.plan
      ~config:sample_config
      ~sources:sample_sources
      ~assets:(extra @ required_assets)
      ()
    |> Or_error.map ~f:(fun _ -> ())
  in
  let exact_collision =
    check_assets
      [ { Bitz.Source.Asset.source_path = "public/rss.xml"
        ; output_path = Bitz.Rel_path.of_string "rss.xml" |> Or_error.ok_exn
        }
      ]
  in
  let case_collision =
    check_assets
      [ { Bitz.Source.Asset.source_path = "public/INDEX.HTML"
        ; output_path = Bitz.Rel_path.of_string "INDEX.HTML" |> Or_error.ok_exn
        }
      ]
  in
  let prefix_collision =
    check_assets
      [ { Bitz.Source.Asset.source_path = "public/blog"
        ; output_path = Bitz.Rel_path.of_string "blog" |> Or_error.ok_exn
        }
      ]
  in
  let missing_assets =
    Bitz.Build.plan ~config:sample_config ~sources:sample_sources ~assets:[] ()
    |> Or_error.map ~f:(fun _ -> ())
  in
  print_s
    [%message
      (exact_collision : unit Or_error.t)
        (case_collision : unit Or_error.t)
        (prefix_collision : unit Or_error.t)
        (missing_assets : unit Or_error.t)];
  [%expect
    {|
    ((plan.summary
      ((published_posts 2) (article_pages 1) (tag_pages 0) (generated_files 7)
       (copied_assets 5)))
     (manifest
      (.nojekyll 404.html blog/index.html blog/the_struggle/index.html
       css/site.css favicon.ico favicon.svg index.html js/orrery.js js/theme.js
       rss.xml tags/index.html)))
    ((exact_collision
      (Error
       "<site> [output]: (\"output path collision detected\" (exact_duplicates (rss.xml)))"))
     (case_collision
      (Error
        "<site> [output]: (\"case-insensitive output path collision detected\"\
       \n (case_collisions ((INDEX.HTML index.html))))"))
     (prefix_collision
      (Error
        "<site> [output]: (\"output file-vs-directory prefix collision detected\"\
       \n (prefix_conflicts (((blog) (blog/index.html blog/the_struggle/index.html)))))"))
     (missing_assets
      (Error
        "<site> [assets]: missing required template asset 'css/site.css'\
       \n<site> [assets]: missing required template asset 'favicon.ico'\
       \n<site> [assets]: missing required template asset 'favicon.svg'\
       \n<site> [assets]: missing required template asset 'js/orrery.js'\
       \n<site> [assets]: missing required template asset 'js/theme.js'")))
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
