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
    content/blog/b_broken_links.md:10 [link]: unknown heading fragment '#nope' in current article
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
    content/blog/bad.md:11 [link]: unsafe or unsupported URI scheme 'data (only data:image/{gif,png,jpeg,webp} allowed)' in "data:text/html,abc"
    content/blog/bad.md:12 [link]: unsafe or unsupported URI scheme 'javascript' in "javascript:example"
    content/blog/bad.md:13 [image]: unknown internal image asset "/blog/good/"
    content/blog/bad.md:14 [link]: unknown heading fragment '#nonesuch' in destination "/blog/good/index.html#nonesuch"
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
