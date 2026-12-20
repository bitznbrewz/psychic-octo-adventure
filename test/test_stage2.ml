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
    <span class="tok-kw">G1</span> <span class="tok-type">X</span><span class="tok-num">10.5</span> <span class="tok-type">Y</span><span class="tok-num">20.0</span> <span class="tok-type">Z</span><span class="tok-num">0.2</span> <span class="tok-type">F</span><span class="tok-num">1500</span></code></pre>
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
    content/blog/a_broken_meta.md: (("invalid calendar date" (key date) (trimmed 2026-02-30))
     (Invalid_argument
       "Date.of_string (2026-02-30): (Invalid_argument\
      \n  \"Date.create_exn ~y:2026 ~m:Feb ~d:30 error: 28 day month violation\")"))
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
    tags: [3d-printing, ubiquiti]
    ---

    Write your post here.

    (round_trip (draft true) (title "Core One & \"UniFi\" VLANs")
     (tags (3d-printing ubiquiti)))
    |}]
;;
