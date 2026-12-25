# bitznbrewz blog

The static site generator for [bitznbrewz.xyz](https://bitznbrewz.xyz). The blog builds and previews with `bitz`, written in [Blood](https://github.com/anomalyco/blood) with [Ichor v0.2.0](https://github.com/bitznbrewz/ichor/tree/v0.2.0). GitHub Pages hosts the generated files.

## Build and preview

Install [Blood 0.0.19](https://github.com/anomalyco/blood/releases/tag/v0.0.19), Clang 16 or newer and Git. If you already have a newer Blood installation, use `blood toolchain install 0.0.19` to install the pinned version alongside it. From the repository root, select the compiler for this shell and build `bitz` with Ichor included.

```sh
export PATH="$HOME/.blood/bin:$PATH"
export BLOOD_TOOLCHAIN=0.0.19
(cd blood && blood pkg fetch && blood build --release -o bitz)
./blood/bitz check
./blood/bitz build
./blood/bitz serve
```

Open [127.0.0.1:3000](http://127.0.0.1:3000/). The server reads `pages/` on each request. After editing a post or asset, rerun `./blood/bitz build` in another terminal and refresh the page. Use `-port 0` for a free port or Ctrl-C to stop.

## Write a post

Create a draft, check it and preview it separately from the publishable build.

```sh
./blood/bitz new "My New Post" -tags ai,3d-printing
./blood/bitz check -drafts
./blood/bitz build -drafts -output pages-blood
./blood/bitz serve -output pages-blood -port 3001
```

Set `draft: false` in the new Markdown file when it is ready to publish. Draft builds include unpublished content in the feed and listings. Keep `pages-blood/` local.

## Deployment

The [Pages workflow](.github/workflows/pages.yml) checks, tests and lints the Blood code, exercises the release CLI and builds `pages/` without drafts. Pull requests run these checks. Only pushes to `main` and manual runs on `main` upload and deploy the generated files to GitHub Pages.

See the [generator guide](blood/README.md) for command flags, local checks and the Ichor integration.

## Crimson Keep theme

The [stylesheet](public/css/site.css) layers [pixel art](public/images/keep.svg) over a [castle panorama](public/images/keep.webp). The homepage shows the newest visible post. The blog and tag archives give the first entry the same candlelit book and list older posts by date. Articles use a shorter header and a narrower reading column.

All type is monospaced and served locally. [IBM Plex Mono](public/fonts/ibm-plex-mono-LICENSE.txt) sets the body and code, [Departure Mono](public/fonts/departure-mono-LICENSE.txt) sets navigation and labels, and [VT323](public/fonts/vt323-LICENSE.txt) sets headlines. Each ships with its SIL Open Font License. [Keep](public/fonts/keep-title.woff2) contains the custom pixel capitals for the `bitznbrewz` wordmark.

The site opens in dark mode. The sun in the footer switches to a light reading palette, which [the theme script](public/js/theme.js) remembers when local storage is available. Reading, navigation and heading permalinks work without JavaScript.

CSS animates drifting mist and pixel embers over the castle, with candlelight around the book. Crimson liquid rises inside navigation links, tags, action buttons and the theme toggle on hover, keyboard focus or touch. With reduced motion enabled, the scene stays still and buttons change state instantly.

## Custom Markdown blocks

Ichor highlights code at build time for languages including `bash`, `yaml`, `json`, `python`, `ts`, `js`, `gcode` and `diff`. It also renders three custom fenced blocks.

- ```` ```print-spec ```` — 3D printing specification card (`printer`, `material`, `nozzle_mm`, `layer_height_mm`, `infill_percent`, optional `print_time`, `filament_g`, `notes`)
- ```` ```vlan-table ```` — Ubiquiti / homelab VLAN table (`id`, `name`, `subnet`, optional `gateway`, `purpose`)
- ```` ```callout note|tip|warning ```` — styled callout aside

## Layout

- `site.sexp` — site metadata and URLs
- `content/blog/` — Markdown posts with YAML frontmatter (optional `tags: [...]`)
- `public/` — CSS, theme switch, favicons, fonts and images
- `blood/` — CLI, Ichor integration, templates, tests and fixtures
- [test/cli.sh](test/cli.sh) — release CLI integration tests
