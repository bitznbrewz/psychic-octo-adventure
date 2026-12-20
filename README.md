# What the Bitz

Personal blog (`bitznbrewz.xyz`) built with a custom Jane Street–style OCaml static site generator (`bitz`) and plain modern CSS.

## Local Development

```sh
eval $(opam env --switch=5.4.0 --set-switch)
dune runtest
dune exec -- bitz check
dune exec -- bitz build
python3 -m http.server 3000 --directory pages
```

## Layout

- `site.sexp` — site metadata and URLs
- `content/blog/` — Markdown posts with YAML frontmatter
- `public/` — plain CSS, vanilla JS (theme toggle & homepage orrery), fonts, and images
- `lib/` — pure functional core (no I/O)
- `bin/` — `Core_unix.Command` CLI (`bitz build`, `bitz check`)
- `test/` — Jane Street `ppx_expect` inline tests
