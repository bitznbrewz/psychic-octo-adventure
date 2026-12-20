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
python3 -m http.server 3000 --directory pages
```

## Layout

- `site.sexp` — site metadata and URLs
- `content/blog/` — Markdown posts with YAML frontmatter
- `public/` — plain CSS, vanilla JS (theme toggle & homepage orrery), favicons, fonts, and images
- `lib/` — pure functional core (no I/O)
- `bin/` — `Core_unix.Command` CLI (`bitz build`, `bitz check`)
- `test/` — Jane Street `ppx_expect` inline tests and CLI integration tests
