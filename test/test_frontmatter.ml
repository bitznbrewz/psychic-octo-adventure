open! Core
open Expect_test_helpers_core

let make_blog_source ~slug_raw contents =
  { Bitz.Source.path =
      Bitz.Rel_path.of_segments [ "content"; "blog"; slug_raw ^ ".md" ] |> Or_error.ok_exn
  ; slug_raw
  ; contents
  }
;;

let%expect_test "post parsing handles internal articles, external links, and defaults" =
  let internal =
    make_blog_source
      ~slug_raw:"the_struggle"
      {|---
external: false
title: "Degeneracy and the Impending Identity Crisis"
description: "An essay"
date: 2023-11-12
---

Hello **world**!
|}
  in
  let external_ =
    make_blog_source
      ~slug_raw:"ext_link"
      {|---
external: true
title: "External Post"
url: https://example.com/post
date: 2024-01-15
draft: true
---
|}
  in
  List.iter [ internal; external_ ] ~f:(fun src ->
    match Bitz.Post.of_source src with
    | Error err -> print_s [%message "unexpected error" (err : Error.t)]
    | Ok post ->
      print_s
        [%message
          "parsed"
            ~metadata:(post.metadata : Bitz.Post.metadata)
            ~destination:(Bitz.Post.destination post : Bitz.Route.t)]);
  [%expect
    {|
    (parsed
      (metadata (
        (slug the_struggle)
        (title "Degeneracy and the Impending Identity Crisis")
        (date     2023-11-12)
        (draft    false)
        (featured false)))
      (destination (Article the_struggle)))
    (parsed
      (metadata (
        (slug     ext_link)
        (title    "External Post")
        (date     2024-01-15)
        (draft    true)
        (featured false)))
      (destination (External https://example.com/post)))
    |}]
;;

let%expect_test "post parsing reports multiple independent field errors together" =
  let bad =
    make_blog_source
      ~slug_raw:"Bad Slug"
      {|---
external: false
date: 2026-02-30
draft: "yes"
---
Body
|}
  in
  print_s [%sexp (Bitz.Post.of_source bad : _ Or_error.t)];
  [%expect
    {|
    (Error (
      ("invalid blog post" (path "content/blog/Bad Slug.md"))
      ("slug contains invalid characters (allowed: lowercase a-z, 0-9, '-', '_')"
       (raw "Bad Slug"))
      ("missing required frontmatter field" (key title))
      (("invalid calendar date"
         (key     date)
         (trimmed 2026-02-30))
       (Invalid_argument
        "Date.of_string (2026-02-30): (Invalid_argument\n  \"Date.create_exn ~y:2026 ~m:Feb ~d:30 error: 28 day month violation\")"))
      ("frontmatter field has unexpected type"
        (key         draft)
        (expected    bool)
        (actual_kind string))))
    |}]
;;
