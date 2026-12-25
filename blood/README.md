# Working on bitz

[bitz](../README.md) is the static site generator for bitznbrewz. The [package manifest](package.blood) selects Blood 0.0.19, [Ichor v0.2.0](https://github.com/bitznbrewz/ichor/tree/v0.2.0) and Blood’s `http` package. The [lockfile](package.lock) pins Ichor to [da05fa0](https://github.com/bitznbrewz/ichor/commit/da05fa0093e4ec7a2a174712a508f82f117bda9d). The release executable includes both dependencies.

## Check a change

Follow the [setup instructions](../README.md#build-and-preview) and run these commands from the repository root. The [Pages workflow](../.github/workflows/pages.yml) runs the same checks on pull requests.

```sh
export BLOOD_TOOLCHAIN=0.0.19
(
  set -e
  cd blood
  blood pkg fetch
  git diff --exit-code -- package.lock
  blood check
  blood test
  blood lint
  blood build --release -o bitz
)
./test/cli.sh
./blood/bitz check
./blood/bitz build -output pages
```

During development, run `blood test` inside this directory. To rerun a specific suite, pass its filename, for example `blood test validation_tests.blood`.

- [CLI tests](cli_tests.blood) run complete commands with an in-memory filesystem, fixed clock and captured streams. [Preview tests](serve_tests.blood) exercise HTTP responses without opening a socket.
- [Validation tests](validation_tests.blood) check field types, URL authorities and link and image destinations. They assert the source location of each error. Seeded tests also cover escaping, draft round trips, slugs and deterministic output.
- [Publisher tests](publish_tests.blood) cover ownership, binary outputs, symlinks, failed staging and rollback. The [Bash integration suite](../test/cli.sh) runs the compiled binary against [fixture posts](testdata/blog) in a temporary directory. It uses `curl` to check the preview server on a temporary loopback port. Run it as a regular user to include permission failures.

## Commands

| Command | Behavior |
| --- | --- |
| `check` | Read `-config site.sexp`, `-content content` and `-public public`. Validate and render the entire site in memory. |
| `build` | Validate the same inputs and write to `-output pages`. Pass `-drafts` to either command to include drafts. |
| `serve` | Preview a built directory on `127.0.0.1`. The defaults are `-output pages` and `-port 3000`. Use `-port 0` to choose a free port. |
| `new "Post title"` | Create a draft in `content/blog/`. Accepts `-content DIR`, `-slug SLUG`, `-tags a,b` and `-date YYYY-MM-DD`. The date defaults to today in local time. |

For a title starting with a dash, put the flags first and use `--` before the title, for example `./blood/bitz new -tags compiler -- "-O2 vs -O3"`.

`build` stages files beside the destination and uses a lock during publication. If the final rename fails, it attempts to restore the previous site. Both `build` and `serve` verify the contents of the `.bitz-output` marker. Use `-force` only to replace a nonempty directory you intend to discard. The protected input and symlink checks still apply.

`serve` accepts only marked output directories. It reads files on demand, so rerun `build` and refresh after an edit. The server handles GET and HEAD, preserves queries on directory redirects and returns the blog’s `404.html` for missing pages. Hidden paths and symlinks are inaccessible.

## How the site uses Ichor

The blog uses [Ichor’s library APIs](https://github.com/bitznbrewz/ichor/blob/v0.2.0/docs/libraries.md) with a custom site plan for `content/blog/*.md`, `/blog/` routes, RSS permalinks and the [Crimson Keep theme](../README.md#crimson-keep-theme).

- [config.blood](config.blood) reads `site.sexp`. [frontmatter.blood](frontmatter.blood) uses Ichor’s typed YAML accessors for the required `external` flag and optional `ogImagePath` and `canonicalUrl` fields.
- [post.blood](post.blood) retains valid fields when other metadata is invalid. [markdown.blood](markdown.blood) passes source locations and reserved template IDs to `ichor.markdown.render`. Ichor renders headings, footnotes, highlighted code, math, tables, callouts, `print-spec` and `vlan-table`.
- [links.blood](links.blood) registers pages, IDs and static files in `ichor.links.Index`. The index checks links, images, URL authorities and fragments offline. Existing homepage links to `#orrery-portal` and `#orrery-canvas` still reach the Blog link and the castle masthead.
- [plan.blood](plan.blood) assembles an `ichor.Plan` from the site’s [templates](template.blood), [listings](listing.blood) and [RSS feed](feed.blood). [publish.blood](publish.blood) validates the outputs before staging them.
- [serve.blood](serve.blood) connects Blood’s HTTP listener and file reader to `ichor.preview.serve` for URL decoding, host checks, directory indexes, content types and 404 responses.
