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
        (slug        the_struggle)
        (source_path content/blog/the_struggle.md)
        (title "Degeneracy and the Impending Identity Crisis")
        (date     2023-11-12)
        (draft    false)
        (featured false)
        (tags ())))
      (destination (Article the_struggle)))
    (parsed
      (metadata (
        (slug        ext_link)
        (source_path content/blog/ext_link.md)
        (title       "External Post")
        (date        2024-01-15)
        (draft       true)
        (featured    false)
        (tags ())))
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
      "content/blog/Bad Slug.md [date]: (\"invalid calendar date\" (field date) (trimmed 2026-02-30))\ncontent/blog/Bad Slug.md [draft]: (\"frontmatter field has unexpected type\" (key draft) (expected bool)\n (actual_kind string))\ncontent/blog/Bad Slug.md [slug]: (\"slug contains invalid characters (allowed: lowercase a-z, 0-9, '-', '_')\"\n (raw \"Bad Slug\"))\ncontent/blog/Bad Slug.md [title]: (\"missing required frontmatter field\" (key title))"))
    |}]
;;

let%expect_test "indented --- inside YAML block scalar does not leak draft" =
  let block_scalar_draft =
    make_blog_source
      ~slug_raw:"block_scalar"
      {|---
external: false
title: Sample
date: 2023-11-12
description: |
  First paragraph
  ---
  Second paragraph
draft: true
---
Private body
|}
  in
  let post = Bitz.Post.of_source block_scalar_draft |> Or_error.ok_exn in
  let site = Bitz.Site.create ~posts:[ post ] () |> Or_error.ok_exn in
  let description =
    match post.content with
    | Article { description; _ } -> description
    | External _ -> None
  in
  print_s
    [%message
      "block_scalar"
        ~draft:(Bitz.Post.draft post : bool)
        (description : string option)
        ~published_count:(List.length (Bitz.Site.published_posts site) : int)];
  [%expect
    {|
    (block_scalar
      (draft true)
      (description ("First paragraph\n---\nSecond paragraph"))
      (published_count 0))
    |}]
;;

let%expect_test "multi-document YAML frontmatter is rejected" =
  let multi_doc =
    make_blog_source
      ~slug_raw:"multi_doc"
      {|---
external: false
title: First Doc
date: 2023-11-12
...
draft: true
---
Body
|}
  in
  print_s [%sexp (Bitz.Post.of_source multi_doc : _ Or_error.t)];
  [%expect
    {|
    (Error (
      ("invalid blog post" (path content/blog/multi_doc.md))
      "content/blog/multi_doc.md [frontmatter]: (\"failed to parse YAML\"\n (msg\n  \"error calling parser: did not find expected <document start> character 0 position 0 returned: 0\"))"))
    |}]
;;

let%expect_test "explicit null boolean flags are rejected rather than defaulting to false"
  =
  let null_draft =
    make_blog_source
      ~slug_raw:"null_draft"
      {|---
external: false
title: Incomplete
date: 2023-11-12
draft:
---
Body
|}
  in
  let explicit_null_draft =
    make_blog_source
      ~slug_raw:"explicit_null_draft"
      {|---
external: false
title: Incomplete
date: 2023-11-12
draft: null
---
Body
|}
  in
  List.iter [ null_draft; explicit_null_draft ] ~f:(fun src ->
    print_s [%sexp (Bitz.Post.of_source src : _ Or_error.t)]);
  [%expect
    {|
    (Error (
      ("invalid blog post" (path content/blog/null_draft.md))
      "content/blog/null_draft.md [draft]: (\"frontmatter field has unexpected type\" (key draft) (expected bool)\n (actual_kind null))"))
    (Error (
      ("invalid blog post" (path content/blog/explicit_null_draft.md))
      "content/blog/explicit_null_draft.md [draft]: (\"frontmatter field has unexpected type\" (key draft) (expected bool)\n (actual_kind null))"))
    |}]
;;

let%expect_test "malformed URLs and invalid site base origins are rejected" =
  let url_cases =
    [ "https://example.org/path?a=1"
    ; "https://127.0.0.1:8080/ok"
    ; "https://[::1]/ok"
    ; "https://[:::]"
    ; "https://[1::2::3]"
    ; "https://999.999.999.999"
    ; "https://1.2.3"
    ; "https://0x100000000"
    ; "https://example.0xff"
    ; "https://0xdeadbeef.dev"
    ; "https://bad host/path"
    ; "https://example.org:abc"
    ; "https://example.org:65536"
    ; "https://user:pass@example.org"
    ; "ftp://example.org"
    ]
  in
  List.iter url_cases ~f:(fun raw ->
    print_s
      [%message
        "url"
          (raw : string)
          ~result:(Bitz.External_url.of_string raw : Bitz.External_url.t Or_error.t)]);
  let origin_cases =
    [ "https://bitznbrewz.xyz"
    ; "https://bitznbrewz.xyz/"
    ; "https://bitznbrewz.xyz/sub"
    ; "https://bitznbrewz.xyz?q=1"
    ; "https://bitznbrewz.xyz#frag"
    ]
  in
  List.iter origin_cases ~f:(fun raw ->
    print_s
      [%message
        "origin"
          (raw : string)
          ~result:
            (Bitz.External_url.of_origin_string raw : Bitz.External_url.t Or_error.t)]);
  [%expect
    {|
    (url
      (raw https://example.org/path?a=1)
      (result (Ok https://example.org/path?a=1)))
    (url (raw https://127.0.0.1:8080/ok) (result (Ok https://127.0.0.1:8080/ok)))
    (url (raw https://[::1]/ok) (result (Ok https://[::1]/ok)))
    (url
      (raw https://[:::])
      (result (Error ("invalid IPv6 host in URL" (host [:::])))))
    (url
      (raw https://[1::2::3])
      (result (Error ("invalid IPv6 host in URL" (host [1::2::3])))))
    (url
      (raw https://999.999.999.999)
      (result (Error ("invalid host in URL" (host 999.999.999.999)))))
    (url
      (raw https://1.2.3)
      (result (Error ("invalid host in URL" (host 1.2.3)))))
    (url
      (raw https://0x100000000)
      (result (Error ("invalid host in URL" (host 0x100000000)))))
    (url
      (raw https://example.0xff)
      (result (Error ("invalid host in URL" (host example.0xff)))))
    (url (raw https://0xdeadbeef.dev) (result (Ok https://0xdeadbeef.dev)))
    (url
      (raw "https://bad host/path")
      (result (
        Error (
          "URL must not contain whitespace or control characters"
          (trimmed "https://bad host/path")))))
    (url
      (raw https://example.org:abc)
      (result (Error ("URL port must be a valid integer" (port_str abc)))))
    (url
      (raw https://example.org:65536)
      (result (Error ("URL port must be in range 1..65535" (port_str 65536)))))
    (url
      (raw https://user:pass@example.org)
      (result (
        Error (
          "URL must not contain userinfo credentials"
          (raw https://user:pass@example.org)))))
    (url
      (raw ftp://example.org)
      (result (
        Error (
          "URL scheme must be http or https"
          (raw    ftp://example.org)
          (scheme ftp)))))
    (origin (raw https://bitznbrewz.xyz) (result (Ok https://bitznbrewz.xyz)))
    (origin (raw https://bitznbrewz.xyz/) (result (Ok https://bitznbrewz.xyz)))
    (origin
      (raw https://bitznbrewz.xyz/sub)
      (result (
        Error (
          "site base_url must be a plain origin (scheme://host[:port]) without path, query, or fragment"
          (url https://bitznbrewz.xyz/sub)))))
    (origin
      (raw https://bitznbrewz.xyz?q=1)
      (result (
        Error (
          "site base_url must be a plain origin (scheme://host[:port]) without path, query, or fragment"
          (url https://bitznbrewz.xyz?q=1)))))
    (origin
      (raw https://bitznbrewz.xyz#frag)
      (result (
        Error (
          "site base_url must be a plain origin (scheme://host[:port]) without path, query, or fragment"
          (url https://bitznbrewz.xyz#frag)))))
    |}]
;;

let%expect_test "XML-incompatible Unicode scalars are rejected in metadata" =
  let bad_title =
    make_blog_source
      ~slug_raw:"bad_unicode"
      "---\nexternal: false\ntitle: \"Bad \\uFFFE Title\"\ndate: 2023-11-12\n---\nBody\n"
  in
  print_s [%sexp (Bitz.Post.of_source bad_title : _ Or_error.t)];
  [%expect
    {|
    (Error (
      ("invalid blog post" (path content/blog/bad_unicode.md))
      "content/blog/bad_unicode.md [title]: (\"text contains XML-incompatible Unicode scalar\" (field title)\n (codepoint U+FFFE))"))
    |}]
;;

let%expect_test "YAML merge keys are rejected so draft intent cannot be silently dropped" =
  let merge_key =
    make_blog_source
      ~slug_raw:"merge_draft"
      {|---
external: false
title: Merge Test
date: 2023-11-12
<<: {draft: true}
---
Secret
|}
  in
  print_s [%sexp (Bitz.Post.of_source merge_key : _ Or_error.t)];
  [%expect
    {|
    (Error (
      ("invalid blog post" (path content/blog/merge_draft.md))
      "content/blog/merge_draft.md [frontmatter]: YAML merge key ('<<') is not supported"))
    |}]
;;
