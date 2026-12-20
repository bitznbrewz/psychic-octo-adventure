# bitznbrewz blog

Personal blog (`bitznbrewz.xyz`) built with a custom Jane Street–style OCaml 5.4 static site generator (`bitz`) and plain modern CSS.

## Fresh-Checkout Setup

```sh
# Create or select a vanilla OCaml 5.4.0 opam switch
opam switch create 5.4.0 5.4.0   # or: opam switch 5.4.0
eval $(opam env)

# Install library, test, and pinned ocamlformat (0.30.0) dependencies
opam install . --deps-only --with-test -y
```

## Local Development

```sh
dune build @fmt
dune runtest
dune exec -- bitz check
dune exec -- bitz build
dune exec -- bitz new "My New Post" -tags ai,3d-printing
python3 -m http.server 3000 --directory pages
```

## Custom Markdown Blocks

Posts support build-time syntax highlighting (`ocaml`, `bash`, `yaml`, `json`, `python`, `ts`/`js`, `gcode`, `diff`) plus custom typed fenced blocks:

- ```` ```print-spec ```` — 3D printing specification card (`printer`, `material`, `nozzle_mm`, `layer_height_mm`, `infill_percent`, optional `print_time`, `filament_g`, `notes`)
- ```` ```vlan-table ```` — Ubiquiti / homelab VLAN table (`id`, `name`, `subnet`, optional `gateway`, `purpose`)
- ```` ```callout note|tip|warning ```` — styled callout aside

## Layout

- `site.sexp` — site metadata and URLs
- `content/blog/` — Markdown posts with YAML frontmatter (optional `tags: [...]`)
- `public/` — plain CSS, vanilla JS (theme toggle & homepage orrery), favicons, fonts, and images
- `lib/` — pure functional core (no I/O): domain types, `Cmarkit` AST transforms, link checker, HTML/RSS renderers, diagnostics
- `bin/` — `Core_unix.Command` CLI (`bitz build`, `bitz check`, `bitz new`)
- `test/` — Jane Street `ppx_expect`, `Base_quickcheck`, and Dune cram CLI tests
