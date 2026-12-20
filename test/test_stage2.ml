open! Core

let sample_config =
  Bitz.Config.of_sexp_string
    {|((title "bitznbrewz blog")
       (description "Periodic word soup")
       (base_url "https://bitznbrewz.xyz")
       (author "bitznbrewz"))|}
  |> Or_error.ok_exn
;;

let required_assets =
  List.map Bitz.Template.required_assets ~f:(fun rel_path ->
    { Bitz.Source.Asset.source_path = "public/" ^ Bitz.Rel_path.to_string rel_path
    ; output_path = rel_path
    })
;;

let%expect_test
    "markdown deduplicates headings, highlights code, and renders custom 3D-print, VLAN, \
     and callout blocks"
  =
  let md_src =
    {|## Setup

First section.

## Setup

Second section with duplicate heading.

```print-spec
printer: Prusa CORE One
material: PETG
nozzle_mm: 0.4
layer_height_mm: 0.2
infill_percent: 15
print_time: 2h 14m
filament_g: 48
notes: Gyroid infill, textured PEI sheet
```

```vlan-table
- id: 10
  name: Trusted
  subnet: 10.0.10.0/24
  gateway: 10.0.10.1
  purpose: Workstations
- id: 30
  name: IoT
  subnet: 10.0.30.0/24
  gateway: 10.0.30.1
  purpose: Printers & sensors
```

```callout tip
Use **PETG** for rack brackets near warm switches.
```

```ocaml
let answer = 42 (* comment <tag> *)
```

```gcode
G28 ; Home all axes
G1 X10.5 Y20.0 Z0.2 F1500
G1X10Y30E4F800
```
|}
  in
  let md = Bitz.Markdown.of_string md_src |> Or_error.ok_exn in
  print_s [%message "headings" ~heading_ids:(Bitz.Markdown.heading_ids md : String.Set.t)];
  print_endline (Bitz.Markdown.to_html_string md);
  [%expect
    {|
    (headings (heading_ids (setup setup-2)))
    <h2 id="setup"><a class="anchor" aria-hidden="true" href="#setup"></a>Setup</h2>
    <p>First section.</p>
    <h2 id="setup-2"><a class="anchor" aria-hidden="true" href="#setup-2"></a>Setup</h2>
    <p>Second section with duplicate heading.</p>
    <aside class="print-spec-card" aria-label="3D Print Specification"><div class="spec-card-header">3D Print Spec</div><dl class="spec-grid"><div class="spec-item"><dt>Printer</dt><dd>Prusa CORE One</dd></div><div class="spec-item"><dt>Material</dt><dd>PETG</dd></div><div class="spec-item"><dt>Nozzle</dt><dd>0.4 mm</dd></div><div class="spec-item"><dt>Layer height</dt><dd>0.2 mm</dd></div><div class="spec-item"><dt>Infill</dt><dd>15%</dd></div><div class="spec-item"><dt>Print time</dt><dd>2h 14m</dd></div><div class="spec-item"><dt>Filament</dt><dd>48 g</dd></div></dl><p class="spec-notes">Gyroid infill, textured PEI sheet</p></aside>
    <div class="vlan-card"><div class="spec-card-header">Network VLANs</div><table><thead><tr><th>VLAN</th><th>Name</th><th>Subnet</th><th>Gateway</th><th>Purpose</th></tr></thead><tbody><tr><td><code>10</code></td><td>Trusted</td><td><code>10.0.10.0/24</code></td><td><code>10.0.10.1</code></td><td>Workstations</td></tr><tr><td><code>30</code></td><td>IoT</td><td><code>10.0.30.0/24</code></td><td><code>10.0.30.1</code></td><td>Printers &amp; sensors</td></tr></tbody></table></div>
    <aside class="callout callout-tip"><div class="callout-title">Tip</div><div class="callout-body"><p>Use <strong>PETG</strong> for rack brackets near warm switches.</p>
    </div></aside>
    <pre class="code-block" data-lang="ocaml"><code class="language-ocaml"><span class="tok-kw">let</span> answer = <span class="tok-num">42</span> <span class="tok-com">(* comment &lt;tag&gt; *)</span></code></pre>
    <pre class="code-block" data-lang="gcode"><code class="language-gcode"><span class="tok-kw">G28</span> <span class="tok-com">; Home all axes</span>
    <span class="tok-kw">G1</span> <span class="tok-type">X</span><span class="tok-num">10.5</span> <span class="tok-type">Y</span><span class="tok-num">20.0</span> <span class="tok-type">Z</span><span class="tok-num">0.2</span> <span class="tok-type">F</span><span class="tok-num">1500</span>
    <span class="tok-kw">G1</span><span class="tok-type">X</span><span class="tok-num">10</span><span class="tok-type">Y</span><span class="tok-num">30</span><span class="tok-type">E</span><span class="tok-num">4</span><span class="tok-type">F</span><span class="tok-num">800</span></code></pre>
    |}]
;;

let%expect_test
    "partial-success build accumulates frontmatter errors, custom block errors, and \
     broken links across multiple posts together"
  =
  let sources =
    [ { Bitz.Source.path =
          Bitz.Rel_path.of_string "content/blog/a_broken_meta.md" |> Or_error.ok_exn
      ; slug_raw = "a_broken_meta"
      ; contents =
          {|---
external: false
title: Bad Meta
date: 2026-02-30
---
Body
|}
      }
    ; { Bitz.Source.path =
          Bitz.Rel_path.of_string "content/blog/b_broken_links.md" |> Or_error.ok_exn
      ; slug_raw = "b_broken_links"
      ; contents =
          {|---
external: false
title: Link Test
date: 2026-03-01
tags: [ubiquiti, 3d-printing]
---

## Overview

See [missing post](/blog/does-not-exist/) and [bad frag](#nope).
Also see [good self frag](#overview) and [valid tag](/tags/ubiquiti/).
|}
      }
    ; { Bitz.Source.path =
          Bitz.Rel_path.of_string "content/blog/c_bad_block.md" |> Or_error.ok_exn
      ; slug_raw = "c_bad_block"
      ; contents =
          {|---
external: false
title: Bad Spec
date: 2026-03-02
---

```print-spec
printer: Prusa
```
|}
      }
    ]
  in
  (match
     Bitz.Build.plan_with_diagnostics
       ~config:sample_config
       ~sources
       ~assets:required_assets
       ()
   with
   | Ok _ -> print_endline "UNEXPECTED OK"
   | Error diags ->
     List.iter diags ~f:(fun d -> print_endline (Bitz.Diagnostic.format_human d)));
  [%expect
    {|
    content/blog/a_broken_meta.md [date]: ("invalid calendar date" (field date) (trimmed 2026-02-30))
    content/blog/b_broken_links.md:10 [link]: unknown fragment '#nope' in current article
    content/blog/b_broken_links.md:10 [link]: unknown internal destination "/blog/does-not-exist/"
    content/blog/c_bad_block.md:7 [print-spec]: (("missing required field" (key material))
     ("missing required field" (key nozzle_mm))
     ("missing required field" (key layer_height_mm))
     ("missing required field" (key infill_percent)))
    |}]
;;

let%expect_test "tags index and tag pages are generated deterministically" =
  let sources =
    [ { Bitz.Source.path =
          Bitz.Rel_path.of_string "content/blog/prusa_bracket.md" |> Or_error.ok_exn
      ; slug_raw = "prusa_bracket"
      ; contents =
          {|---
external: false
title: "Rack Mount Bracket"
date: 2026-04-01
tags: [ubiquiti, 3d-printing, ubiquiti]
---
## Build

See [tag index](/tags/) and [3D printing](/tags/3d-printing/).
|}
      }
    ]
  in
  let plan =
    Bitz.Build.plan ~config:sample_config ~sources ~assets:required_assets ()
    |> Or_error.ok_exn
  in
  let manifest = List.map plan.artifacts ~f:Bitz.Artifact.destination in
  print_s [%message (plan.summary : Bitz.Build.summary) (manifest : Bitz.Rel_path.t list)];
  [%expect
    {|
    ((plan.summary
      ((published_posts 1) (article_pages 1) (tag_pages 2) (generated_files 9)
       (copied_assets 5)))
     (manifest
      (.nojekyll 404.html blog/index.html blog/prusa_bracket/index.html
       css/site.css favicon.ico favicon.svg index.html js/orrery.js js/theme.js
       rss.xml tags/3d-printing/index.html tags/index.html
       tags/ubiquiti/index.html)))
    |}]
;;

let%expect_test "scaffold suggests slugs and renders draft frontmatter" =
  let slug =
    Bitz.Scaffold.suggest_slug "Core One & UniFi VLANs: Part 1!" |> Or_error.ok_exn
  in
  let tags =
    List.map [ "ubiquiti"; "3d-printing" ] ~f:(fun s ->
      Bitz.Tag.of_string s |> Or_error.ok_exn)
  in
  let rendered =
    Bitz.Scaffold.render_draft_post
      ~title:{|Core One & "UniFi" VLANs|}
      ~date:(Date.of_string "2026-12-20")
      ~tags
    |> Or_error.ok_exn
  in
  print_s [%message (slug : Bitz.Slug.t)];
  print_endline rendered;
  (* Verify scaffolded file parses cleanly back as a draft post *)
  let src =
    { Bitz.Source.path =
        Bitz.Rel_path.of_segments [ "content"; "blog"; Bitz.Slug.to_string slug ^ ".md" ]
        |> Or_error.ok_exn
    ; slug_raw = Bitz.Slug.to_string slug
    ; contents = rendered
    }
  in
  let parsed = Bitz.Post.of_source src |> Or_error.ok_exn in
  print_s
    [%message
      "round_trip"
        ~draft:(Bitz.Post.draft parsed : bool)
        ~title:(Bitz.Post.title parsed : string)
        ~tags:(Bitz.Post.tags parsed : Bitz.Tag.t list)];
  [%expect
    {|
    (slug core-one-unifi-vlans-part-1)
    ---
    external: false
    draft: true
    title: "Core One & \"UniFi\" VLANs"
    description: ""
    date: 2026-12-20
    tags: ["3d-printing", "ubiquiti"]
    ---

    Write your post here.

    (round_trip (draft true) (title "Core One & \"UniFi\" VLANs")
     (tags (3d-printing ubiquiti)))
    |}]
;;

let%expect_test
    "H1, L3, L4: custom blocks safely reject out-of-range VLAN IDs, multi-doc YAML, and \
     invalid print-spec measurements"
  =
  let bad_vlans =
    [ "- id: 1e22\n  name: Big\n  subnet: 10.0.0.0/24"
    ; "- id: -1e22\n  name: Neg\n  subnet: 10.0.0.0/24"
    ; "- id: .inf\n  name: Inf\n  subnet: 10.0.0.0/24"
    ; "- id: .nan\n  name: Nan\n  subnet: 10.0.0.0/24"
    ; "- id: 10.5\n  name: Frac\n  subnet: 10.0.0.0/24"
    ; "- id: 10\n\
      \  name: Ok\n\
      \  subnet: 10.0.0.0/24\n\
       ---\n\
       - id: 4095\n\
      \  name: Bad\n\
      \  subnet: 10.0.1.0/24"
    ]
  in
  List.iteri bad_vlans ~f:(fun i raw ->
    let ok = Or_error.is_ok (Bitz.Custom_block.Vlan_table.parse raw) in
    print_s [%message "vlan" (i : int) (ok : bool)]);
  let bad_spec =
    {|printer: Prusa
material: PETG
nozzle_mm: false
layer_height_mm: abc
infill_percent: -5
|}
  in
  print_s
    [%message
      "bad_spec_is_error"
        ~is_error:(Or_error.is_error (Bitz.Custom_block.Print_spec.parse bad_spec) : bool)];
  [%expect
    {|
    (vlan (i 0) (ok false))
    (vlan (i 1) (ok false))
    (vlan (i 2) (ok false))
    (vlan (i 3) (ok false))
    (vlan (i 4) (ok false))
    (vlan (i 5) (ok false))
    (bad_spec_is_error (is_error true))
    |}]
;;

let%expect_test
    "M1 & M2: YAML-keyword tags round-trip and control chars in titles are rejected"
  =
  let tricky_tags =
    List.map [ "123"; "true"; "null"; "on"; "yes"; "1e9" ] ~f:(fun s ->
      Bitz.Tag.of_string s |> Or_error.ok_exn)
  in
  let rendered =
    Bitz.Scaffold.render_draft_post
      ~title:"Safe Title"
      ~date:(Date.of_string "2026-12-20")
      ~tags:tricky_tags
    |> Or_error.ok_exn
  in
  let parsed =
    Bitz.Post.of_source
      { Bitz.Source.path =
          Bitz.Rel_path.of_string "content/blog/tricky.md" |> Or_error.ok_exn
      ; slug_raw = "tricky"
      ; contents = rendered
      }
    |> Or_error.ok_exn
  in
  print_s [%message "tricky_tags" ~tags:(Bitz.Post.tags parsed : Bitz.Tag.t list)];
  let del_title =
    Bitz.Scaffold.render_draft_post
      ~title:"abc\x7fxyz"
      ~date:(Date.of_string "2026-12-20")
      ~tags:[]
  in
  let c1_title =
    Bitz.Scaffold.render_draft_post
      ~title:"abc\xc2\x81xyz"
      ~date:(Date.of_string "2026-12-20")
      ~tags:[]
  in
  print_s
    [%message
      "control_titles_rejected"
        ~del:(Or_error.is_error del_title : bool)
        ~c1:(Or_error.is_error c1_title : bool)];
  [%expect
    {|
    (tricky_tags (tags (123 1e9 null on true yes)))
    (control_titles_rejected (del true) (c1 true))
    |}]
;;

let%expect_test
    "M3 & M4: heading IDs stay consistent across duplicates, template IDs, callouts, and \
     footnotes"
  =
  let md_src =
    {|## Foo
## Foo
## Foo-2
## !!!
## Main

```callout note
## Inside
```

[^one]: ## Foot

[^unused]: ## Secret

See [^one], [jump](#foot), [callout](#inside), [third](#foo-2-2), [main](#main-2), [hidden](#secret).
|}
  in
  let md = Bitz.Markdown.of_string md_src |> Or_error.ok_exn in
  print_s [%message "heading_ids" ~ids:(Bitz.Markdown.heading_ids md : String.Set.t)];
  let html = Bitz.Markdown.to_html_string md in
  (* Verify every analyzed heading ID appears literally as id="..." in rendered HTML *)
  let all_rendered =
    Set.for_all (Bitz.Markdown.heading_ids md) ~f:(fun id ->
      String.is_substring html ~substring:(sprintf "id=\"%s\"" id))
  in
  let unused_excluded = not (Set.mem (Bitz.Markdown.heading_ids md) "secret") in
  print_s [%message "consistency" (all_rendered : bool) (unused_excluded : bool)];
  [%expect
    {|
    (heading_ids (ids (foo foo-2 foo-2-2 foot inside main-2 section)))
    (consistency (all_rendered true) (unused_excluded true))
    |}]
;;

let%expect_test
    "M5, M6, M7, M8: link checker rejects unsafe schemes and non-image targets, decodes \
     percent-encoded paths/fragments, and checks index.html fragments"
  =
  let extra_assets =
    [ { Bitz.Source.Asset.source_path = "public/a b.png"
      ; output_path = Bitz.Rel_path.of_string "a b.png" |> Or_error.ok_exn
      }
    ; { Bitz.Source.Asset.source_path = "public/é.png"
      ; output_path = Bitz.Rel_path.of_string "é.png" |> Or_error.ok_exn
      }
    ]
  in
  let good_post =
    { Bitz.Source.path = Bitz.Rel_path.of_string "content/blog/good.md" |> Or_error.ok_exn
    ; slug_raw = "good"
    ; contents =
        {|---
external: false
title: Good Links
date: 2026-04-01
tags: [ocaml]
ogImagePath: /a b.png
---

## Café

## Foo

- [space img](/a%20b.png)
- [rel space img](../../a%20b.png)
- [rel utf8 img](../../é.png)
- ![img](/a%20b.png)
- [pct frag](#caf%C3%A9)
- [ascii pct frag](#%66oo)
- [dot norm](/blog/../tags/)
- [explicit index good](/blog/good/index.html#foo)
- [safe data img](data:image/png;base64,iVBORw0KGgo=)
|}
    }
  in
  let good_res =
    Bitz.Build.plan_with_diagnostics
      ~config:sample_config
      ~sources:[ good_post ]
      ~assets:(extra_assets @ required_assets)
      ()
  in
  print_s [%message "good_links_ok" ~ok:(Result.is_ok good_res : bool)];
  let bad_post =
    { Bitz.Source.path = Bitz.Rel_path.of_string "content/blog/bad.md" |> Or_error.ok_exn
    ; slug_raw = "bad"
    ; contents =
        {|---
external: false
title: Bad Links
date: 2026-04-02
ogImagePath: /blog/index.html
---

- [a](javascript:/)
- [b](FiLe:///)
- [c](vbscript:/blog/)
- [d](data:text/html,abc)
- <javascript:example>
- ![html as img](/blog/good/)
- [bad explicit index frag](/blog/good/index.html#nonesuch)
|}
    }
  in
  (match
     Bitz.Build.plan_with_diagnostics
       ~config:sample_config
       ~sources:[ good_post; bad_post ]
       ~assets:(extra_assets @ required_assets)
       ()
   with
   | Ok _ -> print_endline "UNEXPECTED OK"
   | Error diags ->
     List.iter diags ~f:(fun d -> print_endline (Bitz.Diagnostic.format_human d)));
  [%expect
    {|
    (good_links_ok (ok true))
    content/blog/bad.md [ogImagePath]: referenced OG image '/blog/index.html' does not exist in static assets
    content/blog/bad.md:8 [link]: unsafe or unsupported URI scheme 'javascript' in "javascript:/"
    content/blog/bad.md:9 [link]: unsafe or unsupported URI scheme 'file' in "FiLe:///"
    content/blog/bad.md:10 [link]: unsafe or unsupported URI scheme 'vbscript' in "vbscript:/blog/"
    content/blog/bad.md:11 [link]: unsafe or unsupported URI scheme 'data (unsafe or malformed data:image URI)' in "data:text/html,abc"
    content/blog/bad.md:12 [link]: unsafe or unsupported URI scheme 'javascript' in "javascript:example"
    content/blog/bad.md:13 [image]: unknown internal image asset "/blog/good/"
    content/blog/bad.md:14 [link]: unknown fragment '#nonesuch' in destination "/blog/good/index.html#nonesuch"
    |}]
;;

let%expect_test
    "M9: partial-success accumulation keeps independent diagnostics and avoids cascading \
     noise"
  =
  let invalid_block_and_broken_link =
    { Bitz.Source.path =
        Bitz.Rel_path.of_string "content/blog/both_errors.md" |> Or_error.ok_exn
    ; slug_raw = "both_errors"
    ; contents =
        {|---
external: false
title: Both
date: 2026-04-01
---

```print-spec
printer: Prusa
```

See [nope](/blog/missing/).
|}
    }
  in
  let links_to_invalid_block =
    { Bitz.Source.path =
        Bitz.Rel_path.of_string "content/blog/referrer.md" |> Or_error.ok_exn
    ; slug_raw = "referrer"
    ; contents =
        {|---
external: false
title: Referrer
date: 2026-04-02
---
See [both](/blog/both_errors/).
|}
    }
  in
  let draft_dup =
    { Bitz.Source.path =
        Bitz.Rel_path.of_string "content/blog/a_draft_dup.md" |> Or_error.ok_exn
    ; slug_raw = "shared"
    ; contents =
        {|---
external: false
title: Earlier Draft
date: 2026-04-01
draft: true
---
Draft body.
|}
    }
  in
  let pub_dup =
    { Bitz.Source.path =
        Bitz.Rel_path.of_string "content/blog/z_pub_dup.md" |> Or_error.ok_exn
    ; slug_raw = "shared"
    ; contents =
        {|---
external: false
title: Later Published
date: 2026-04-03
draft: false
---
See [broken](/blog/ghost/).
|}
    }
  in
  (match
     Bitz.Build.plan_with_diagnostics
       ~config:sample_config
       ~sources:
         [ invalid_block_and_broken_link; links_to_invalid_block; draft_dup; pub_dup ]
       ~assets:required_assets
       ()
   with
   | Ok _ -> print_endline "UNEXPECTED OK"
   | Error diags ->
     List.iter diags ~f:(fun d -> print_endline (Bitz.Diagnostic.format_human d)));
  [%expect
    {|
    content/blog/both_errors.md:7 [print-spec]: (("missing required field" (key material))
     ("missing required field" (key nozzle_mm))
     ("missing required field" (key layer_height_mm))
     ("missing required field" (key infill_percent)))
    content/blog/both_errors.md:11 [link]: unknown internal destination "/blog/missing/"
    content/blog/z_pub_dup.md [slug]: duplicate slug 'shared' (conflicts with content/blog/a_draft_dup.md)
    content/blog/z_pub_dup.md:7 [link]: unknown internal destination "/blog/ghost/"
    |}]
;;

let extract_dom_ids html =
  let len = String.length html in
  let needle = "id=\"" in
  let nlen = String.length needle in
  let rec loop pos acc =
    if pos + nlen >= len
    then List.rev acc
    else if String.equal (String.sub html ~pos ~len:nlen) needle
    then (
      let start = pos + nlen in
      match String.index_from html start '"' with
      | None -> List.rev acc
      | Some close ->
        let id = String.sub html ~pos:start ~len:(close - start) in
        loop (close + 1) (id :: acc))
    else loop (pos + 1) acc
  in
  loop 0 []
;;

let%expect_test
    "R2 M2: footnotes in article, callout, headings named Fn-1, and cyclic footnotes \
     never emit duplicate DOM IDs"
  =
  let md_src =
    {|## Fn-1

Main text referencing[^1] and cyclic[^a].

```callout note
Callout text referencing[^1].

[^1]: Callout footnote body.
```

[^1]: Main footnote body.

[^a]: Refers to[^b].

[^b]: Refers back to[^a].
|}
  in
  let md = Bitz.Markdown.of_string md_src |> Or_error.ok_exn in
  let html = Bitz.Markdown.to_html_string md in
  let ids = extract_dom_ids html in
  let unique_ids = String.Set.of_list ids in
  let all_unique = Int.equal (List.length ids) (Set.length unique_ids) in
  print_s [%message "dom_ids" (all_unique : bool) (ids : string list)];
  [%expect
    {|
    (dom_ids (all_unique true)
     (ids
      (fn-1 ref-1-fn-1-2 ref-1-fn-a ref-1-fn-1-3 fn-1-2 fn-a ref-1-fn-b fn-1-3
       fn-b ref-2-fn-a)))
    |}]
;;

let%expect_test
    "R2 M1, M3, M5, L3: image destinations, Cmarkit safe-URI parity, encoded dot \
     segments, whitespace, and asset fragments"
  =
  let post =
    { Bitz.Source.path =
        Bitz.Rel_path.of_string "content/blog/r2_links.md" |> Or_error.ok_exn
    ; slug_raw = "r2_links"
    ; contents =
        {|---
external: false
title: R2 Links
date: 2026-04-10
---

## Foo

- ![frag img](#foo)
- ![mailto img](mailto:test@example.org)
- ![upper data](data:image/PNG;base64,iVBORw0KGgo=)
- ![no comma data](data:image/png;base64)
- [trailing space](</favicon.svg >)
- [enc dotdot](/blog/%2e%2e/tags/)
- [enc dot](/%2E/)
- [enc mixed dot](/blog/.%2e/tags/)
- [bad asset frag](/favicon.svg#%ZZ)
- ![bad img frag](/favicon.svg#%ZZ)
- [empty asset frag](/favicon.svg#)
|}
    }
  in
  (match
     Bitz.Build.plan_with_diagnostics
       ~config:sample_config
       ~sources:[ post ]
       ~assets:required_assets
       ()
   with
   | Ok _ -> print_endline "UNEXPECTED OK"
   | Error diags ->
     List.iter diags ~f:(fun d -> print_endline (Bitz.Diagnostic.format_human d)));
  [%expect
    {|
    content/blog/r2_links.md:9 [image]: image destination cannot be a bare fragment: "#foo"
    content/blog/r2_links.md:10 [image]: unsafe or unsupported URI scheme 'mailto (not valid for image)' in "mailto:test@example.org"
    content/blog/r2_links.md:11 [image]: unsafe or unsupported URI scheme 'data (unsafe or malformed data:image URI)' in "data:image/PNG;base64,iVBORw0KGgo="
    content/blog/r2_links.md:12 [image]: unsafe or unsupported URI scheme 'data (unsafe or malformed data:image URI)' in "data:image/png;base64"
    content/blog/r2_links.md:13 [link]: destination contains leading or trailing whitespace: "/favicon.svg "
    content/blog/r2_links.md:14 [link]: ("percent-encoded path segment is unsafe or invalid" (seg %2e%2e))
    content/blog/r2_links.md:15 [link]: ("percent-encoded path segment is unsafe or invalid" (seg %2E))
    content/blog/r2_links.md:16 [link]: ("percent-encoded path segment is unsafe or invalid" (seg .%2e))
    content/blog/r2_links.md:17 [link]: malformed percent-encoding in fragment in "/favicon.svg#%ZZ"
    content/blog/r2_links.md:18 [image]: malformed percent-encoding in fragment in "/favicon.svg#%ZZ"
    content/blog/r2_links.md:19 [link]: empty fragment in "/favicon.svg#"
    |}]
;;

let%expect_test
    "R2 M4: metadata error still reports independent ogImagePath and body link errors"
  =
  let post =
    { Bitz.Source.path =
        Bitz.Rel_path.of_string "content/blog/r2_meta_and_links.md" |> Or_error.ok_exn
    ; slug_raw = "r2_meta_and_links"
    ; contents =
        {|---
external: false
title: Partial Meta
date: 2026-04-10
description: true
ogImagePath: /none.png
---

See [bad](/dead).
|}
    }
  in
  (match
     Bitz.Build.plan_with_diagnostics
       ~config:sample_config
       ~sources:[ post ]
       ~assets:required_assets
       ()
   with
   | Ok _ -> print_endline "UNEXPECTED OK"
   | Error diags ->
     List.iter diags ~f:(fun d -> print_endline (Bitz.Diagnostic.format_human d)));
  [%expect
    {|
    content/blog/r2_meta_and_links.md [description]: ("frontmatter field has unexpected type" (key description) (expected string)
     (actual_kind bool))
    content/blog/r2_meta_and_links.md [ogImagePath]: referenced OG image '/none.png' does not exist in static assets
    content/blog/r2_meta_and_links.md:9 [link]: unknown internal destination "/dead"
    |}]
;;

let%expect_test "R2 L1 & L2: segment length bounds and percent-encoding of static assets" =
  let s100 = String.make 100 'a' in
  let s256 = String.make 256 'a' in
  print_s
    [%message
      "length_bounds"
        ~tag_100:(Or_error.is_ok (Bitz.Tag.of_string s100) : bool)
        ~tag_256:(Or_error.is_error (Bitz.Tag.of_string s256) : bool)
        ~slug_100:(Or_error.is_ok (Bitz.Slug.of_string s100) : bool)
        ~slug_256:(Or_error.is_error (Bitz.Slug.of_string s256) : bool)];
  let literal_pct_asset = Bitz.Rel_path.of_string "a%20b.png" |> Or_error.ok_exn in
  let route = Bitz.Route.Static literal_pct_asset in
  let href = Bitz.Route.to_href route in
  let canonical =
    Bitz.Route.to_canonical_url ~base_url:(Bitz.Config.base_url sample_config) route
  in
  print_s [%message "literal_pct_route" (href : string) (canonical : string)];
  (* End-to-end check: ogImagePath /a%20b.png and Markdown link /a%2520b.png both pass
     and rendered HTML contains encoded OG image URL *)
  let pct_asset =
    { Bitz.Source.Asset.source_path = "public/a%20b.png"
    ; output_path = literal_pct_asset
    }
  in
  let post =
    { Bitz.Source.path =
        Bitz.Rel_path.of_string "content/blog/pct_post.md" |> Or_error.ok_exn
    ; slug_raw = "pct_post"
    ; contents =
        {|---
external: false
title: Percent Asset
date: 2026-04-10
ogImagePath: /a%20b.png
---

See ![literal percent](/a%2520b.png).
|}
    }
  in
  let plan =
    Bitz.Build.plan
      ~config:sample_config
      ~sources:[ post ]
      ~assets:(pct_asset :: required_assets)
      ()
    |> Or_error.ok_exn
  in
  let og_url_present =
    List.exists plan.artifacts ~f:(function
      | Bitz.Artifact.Generated { path; contents }
        when String.equal (Bitz.Rel_path.to_string path) "blog/pct_post/index.html" ->
        String.is_substring
          contents
          ~substring:{|content="https://bitznbrewz.xyz/a%2520b.png"|}
      | _ -> false)
  in
  print_s [%message (og_url_present : bool)];
  [%expect
    {|
    (length_bounds (tag_100 true) (tag_256 true) (slug_100 true) (slug_256 true))
    (literal_pct_route (href /a%2520b.png)
     (canonical https://bitznbrewz.xyz/a%2520b.png))
    (og_url_present true)
    |}]
;;

let%expect_test
    "R3 M1: partial metadata failures preserve self-URL fragment checks and valid tag \
     destinations"
  =
  let post =
    { Bitz.Source.path =
        Bitz.Rel_path.of_string "content/blog/alpha.md" |> Or_error.ok_exn
    ; slug_raw = "alpha"
    ; contents =
        {|---
external: false
title: Alpha
date: 2026-04-12
description: true
tags: [ocaml]
---

- [ok tag](/tags/ocaml/)
- [bad bare](#missing)
- [bad dot](./#missing)
- [bad self url](/blog/alpha/#missing)
|}
    }
  in
  (match
     Bitz.Build.plan_with_diagnostics
       ~config:sample_config
       ~sources:[ post ]
       ~assets:required_assets
       ()
   with
   | Ok _ -> print_endline "UNEXPECTED OK"
   | Error diags ->
     List.iter diags ~f:(fun d -> print_endline (Bitz.Diagnostic.format_human d)));
  [%expect
    {|
    content/blog/alpha.md [description]: ("frontmatter field has unexpected type" (key description) (expected string)
     (actual_kind bool))
    content/blog/alpha.md:10 [link]: unknown fragment '#missing' in current article
    content/blog/alpha.md:11 [link]: unknown fragment '#missing' in destination "./#missing"
    content/blog/alpha.md:12 [link]: unknown fragment '#missing' in destination "/blog/alpha/#missing"
    |}]
;;

let%expect_test
    "R3 M2 & M3: network authority validation, same-origin internal checks, and \
     generated-page + template/footnote fragment checks"
  =
  let good_post =
    { Bitz.Source.path =
        Bitz.Rel_path.of_string "content/blog/r3_good.md" |> Or_error.ok_exn
    ; slug_raw = "r3_good"
    ; contents =
        {|---
external: false
title: R3 Good
date: 2026-04-12
tags: [ocaml]
---

See note[^1], [skip](#main), [toggle](#theme-toggle), [fn](#fn-1),
[home portal](/#orrery-portal), [same-origin ok](https://bitznbrewz.xyz/blog/r3_good/#main),
[same-origin port](https://bitznbrewz.xyz:443/#orrery-portal),
[same-origin proto-rel](//bitznbrewz.xyz/tags/ocaml/#main),
[ext](https://example.org/docs).

[^1]: Footnote body.
|}
    }
  in
  let good_res =
    Bitz.Build.plan_with_diagnostics
      ~config:sample_config
      ~sources:[ good_post ]
      ~assets:required_assets
      ()
  in
  print_s [%message "r3_good_ok" ~ok:(Result.is_ok good_res : bool)];
  let bad_post =
    { Bitz.Source.path =
        Bitz.Rel_path.of_string "content/blog/r3_bad.md" |> Or_error.ok_exn
    ; slug_raw = "r3_bad"
    ; contents =
        {|---
external: false
title: R3 Bad
date: 2026-04-12
tags: [ocaml]
---

- ![wrong](https:#foo)
- [missing](https:/blog/missing/)
- ![invalid](//)
- [abs missing](https://bitznbrewz.xyz/blog/missing/)
- [proto missing](//bitznbrewz.xyz/blog/missing/)
- [abs bad frag](https://bitznbrewz.xyz#missing)
- ![abs html img](https://bitznbrewz.xyz/blog/r3_good/)
- [bad tag frag](/tags/ocaml/#missing)
- [bad blog frag](/blog/#missing)
- [bad home frag](/#missing)
- [bad rss frag](/rss.xml#foo)
- [home-only id on article](#orrery-portal)
|}
    }
  in
  (match
     Bitz.Build.plan_with_diagnostics
       ~config:sample_config
       ~sources:[ good_post; bad_post ]
       ~assets:required_assets
       ()
   with
   | Ok _ -> print_endline "UNEXPECTED OK"
   | Error diags ->
     List.iter diags ~f:(fun d -> print_endline (Bitz.Diagnostic.format_human d)));
  [%expect
    {|
    (r3_good_ok (ok true))
    content/blog/r3_bad.md:8 [image]: invalid URL "https:#foo": ("URL must include scheme://" (raw https:#foo))
    content/blog/r3_bad.md:9 [link]: invalid URL "https:/blog/missing/": ("URL must include scheme://" (raw https:/blog/missing/))
    content/blog/r3_bad.md:10 [image]: invalid URL "//": ("URL host must not be empty" (raw https://))
    content/blog/r3_bad.md:11 [link]: unknown internal destination "https://bitznbrewz.xyz/blog/missing/"
    content/blog/r3_bad.md:12 [link]: unknown internal destination "//bitznbrewz.xyz/blog/missing/"
    content/blog/r3_bad.md:13 [link]: unknown fragment '#missing' in destination "https://bitznbrewz.xyz#missing"
    content/blog/r3_bad.md:14 [image]: unknown internal image asset "https://bitznbrewz.xyz/blog/r3_good/"
    content/blog/r3_bad.md:15 [link]: unknown fragment '#missing' in destination "/tags/ocaml/#missing"
    content/blog/r3_bad.md:16 [link]: unknown fragment '#missing' in destination "/blog/#missing"
    content/blog/r3_bad.md:17 [link]: unknown fragment '#missing' in destination "/#missing"
    content/blog/r3_bad.md:18 [link]: unknown fragment '#foo' in destination "/rss.xml#foo"
    content/blog/r3_bad.md:19 [link]: unknown fragment '#orrery-portal' in current article
    |}]
;;

let%expect_test
    "R3 L1: heading_ids stays heading-only while anchor_ids includes footnotes"
  =
  let refs = List.init 200 ~f:(fun i -> sprintf "[^n%d]" i) |> String.concat ~sep:" " in
  let defs =
    List.init 200 ~f:(fun i -> sprintf "[^n%d]: Note %d." i i) |> String.concat ~sep:"\n"
  in
  let md_src = sprintf "## Top\n\n%s\n\n%s\n" refs defs in
  let md = Bitz.Markdown.of_string md_src |> Or_error.ok_exn in
  let html = Bitz.Markdown.to_html_string md in
  let ids = extract_dom_ids html in
  let all_unique = Int.equal (List.length ids) (Set.length (String.Set.of_list ids)) in
  print_s
    [%message
      "many_footnotes"
        ~headings:(Set.length (Bitz.Markdown.heading_ids md) : int)
        ~anchors:(Set.length (Bitz.Markdown.anchor_ids md) : int)
        ~dom_ids:(List.length ids : int)
        (all_unique : bool)];
  [%expect
    {| (many_footnotes (headings 1) (anchors 401) (dom_ids 401) (all_unique true)) |}]
;;
