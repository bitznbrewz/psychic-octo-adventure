open! Core

let sample_config =
  Bitz.Config.of_sexp_string
    {|((title "What the Bitz")
       (description "Periodic word soup delivered directly from my brain to the page")
       (base_url "https://bitznbrewz.xyz")
       (author "Bitznbrewz"))|}
  |> Or_error.ok_exn
;;

let parse_xml_round_trip xml =
  let input = Xmlm.make_input (`String (0, xml)) in
  let rec drain count =
    if Xmlm.eoi input
    then count
    else (
      ignore (Xmlm.input input : Xmlm.signal);
      drain (count + 1))
  in
  drain 0
;;

let%expect_test "rss2 preserves live guid format, midnight UTC pubDate, and valid XML" =
  let src =
    { Bitz.Source.path =
        Bitz.Rel_path.of_string "content/blog/the_struggle.md" |> Or_error.ok_exn
    ; slug_raw = "the_struggle"
    ; contents =
        {|---
external: false
title: "Degeneracy and the Impending Identity Crisis"
description: "An essay on the decline of social values and the impending mental health crisis"
date: 2023-11-12
draft: false
---
Body text.
|}
    }
  in
  let external_src =
    { Bitz.Source.path = Bitz.Rel_path.of_string "content/blog/ext.md" |> Or_error.ok_exn
    ; slug_raw = "ext"
    ; contents =
        {|---
external: true
title: "External Read"
url: https://example.com/read
date: 2024-02-01
draft: false
---
|}
    }
  in
  let draft_src =
    { Bitz.Source.path =
        Bitz.Rel_path.of_string "content/blog/secret.md" |> Or_error.ok_exn
    ; slug_raw = "secret"
    ; contents =
        {|---
external: false
title: "Hidden Draft"
date: 2026-01-01
draft: true
---
Secret
|}
    }
  in
  let posts =
    List.map [ src; external_src; draft_src ] ~f:(fun s ->
      Bitz.Post.of_source s |> Or_error.ok_exn)
  in
  let site = Bitz.Site.create ~posts () |> Or_error.ok_exn in
  let xml = Bitz.Feed.render_rss2 ~config:sample_config ~site in
  print_endline xml;
  let signal_count = parse_xml_round_trip xml in
  print_s [%message "xml_round_trip_ok" (signal_count : int)];
  [%expect
    {|
    <?xml version="1.0" encoding="UTF-8"?>
    <rss version="2.0"><channel><title>What the Bitz</title><description>Periodic word soup delivered directly from my brain to the page</description><link>https://bitznbrewz.xyz</link><item><title>External Read</title><link>https://example.com/read</link><guid isPermaLink="true">https://example.com/read</guid><pubDate>Thu, 01 Feb 2024 00:00:00 GMT</pubDate></item><item><title>Degeneracy and the Impending Identity Crisis</title><link>https://bitznbrewz.xyz/blog/the_struggle</link><guid isPermaLink="true">https://bitznbrewz.xyz/blog/the_struggle</guid><description>An essay on the decline of social values and the impending mental health crisis</description><pubDate>Sun, 12 Nov 2023 00:00:00 GMT</pubDate></item></channel></rss>

    (xml_round_trip_ok (signal_count 45))
    |}]
;;
