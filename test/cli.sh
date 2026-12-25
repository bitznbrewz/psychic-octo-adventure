#!/usr/bin/env bash
# Exercise the release binary and real filesystem in an isolated site.
set -euo pipefail

repo=$(cd "$(dirname "$0")/.." && pwd -P)
bitz="$repo/blood/bitz"
work=$(mktemp -d "${TMPDIR:-/tmp}/bitz-cli.XXXXXXXX")
server_pid=
cleanup() {
  if [[ -n $server_pid ]]; then
    kill "$server_pid" 2>/dev/null || true
    wait "$server_pid" 2>/dev/null || true
  fi
  chmod -R u+w "$work"
  rm -rf "$work"
}
trap cleanup EXIT
cd -P "$work"
work=$PWD

reject() {
  local reason=$1 status=0
  shift
  "$bitz" "$@" >stdout 2>stderr || status=$?
  if [[ $status != 1 ]] || ! grep -Fq -- "$reason" stderr; then
    printf 'Expected bitz %s to exit 1 with "%s", got %s\n' "$*" "$reason" "$status" >&2
    cat stdout stderr >&2
    exit 1
  fi
}

cp "$repo/site.sexp" .
cp -R "$repo/public" public
cp -R "$repo/blood/testdata" content
cp public/images/og.png 'public/images/gear 100%.png'

# Draft builds and published builds can replace one another without stale files.
"$bitz" check
test ! -e pages
"$bitz" build
grep -Fxq 'bitz-static-site-output' pages/.bitz-output
test -f pages/.nojekyll
test -f pages/tags/printing/index.html
test ! -e pages/blog/external
test ! -e pages/blog/preview
test ! -e pages/tags/preview
if grep -Fq 'Draft with a tag' pages/rss.xml pages/index.html pages/blog/index.html; then
  echo 'Draft leaked into the published feed or listings' >&2
  exit 1
fi
grep -Fq 'https://example.org/post?a=1&amp;b=2' pages/rss.xml
grep -Fq 'class="print-spec-card"' pages/blog/atlas/index.html
cmp 'public/images/gear 100%.png' 'pages/images/gear 100%.png'
cp -R pages published
"$bitz" build -drafts
test -f pages/blog/preview/index.html
test -f pages/tags/preview/index.html
grep -Fq 'Draft with a tag' pages/rss.xml
"$bitz" build
diff -r published pages

# Scaffolding a draft must leave the published site unchanged.
"$bitz" new 'Core One Setup' -tags 3d-printing,ubiquiti,123,true,null -date 2026-12-20
grep -Fxq 'draft: true' content/blog/core-one-setup.md
grep -Fxq 'tags: ["123", "3d-printing", "null", "true", "ubiquiti"]' content/blog/core-one-setup.md
reject 'post file already exists' new 'Core One Setup'
reject 'YYYY-MM-DD' new 'Bad Date' -date 20261220
reject 'YYYY-MM-DD' new 'Bad Date' -date 12/11/2025
reject 'tag must not be empty' new 'Bad Tags' -tags 'a,,b,'
reject 'tags must not be empty' new 'Bad Tags' -tags ''
before=$(date +%F)
"$bitz" new -- '-O2 vs -O3'
after=$(date +%F)
grep -Fxq 'title: "-O2 vs -O3"' content/blog/o2-vs-o3.md
grep -Eq "^date: ($before|$after)$" content/blog/o2-vs-o3.md
"$bitz" build
diff -r published pages

# Preserve file, line and field diagnostics and the last good build on failure.
cp content/invalid.md content/blog/bad.md
reject 'content/blog/bad.md:10 [link]: unknown internal destination' check
sed '1d; s/]: .*/]/' stderr | diff -u content/invalid.errors -
reject 'content/blog/bad.md:24 [vlan-table]' build
diff -r published pages
rm content/blog/bad.md
reject 'missing_content' check -content missing_content
reject 'missing_public' check -public missing_public
touch public/blog
reject 'file-vs-directory prefix collision' check
rm public/blog

# Only an intentional replacement may discard an unowned output.
mkdir unowned
echo keep >unowned/sentinel
reject 'refusing to overwrite' build -output unowned
echo fake-static-site-output >unowned/.bitz-output
reject 'refusing to overwrite' build -output unowned
reject 'whitespace' build -output 'unowned ' -force
grep -Fxq keep unowned/sentinel
"$bitz" build -output unowned -force
diff -r published unowned
reject 'refusing to publish' build -output .
for path in content content/blog public CONTENT; do
  reject 'overlapping protected input' build -output "$path" -force
done
test -f content/blog/atlas.md

# Neither a trailing slash nor a path through a symlink may mask the link.
mkdir -p real/child
ln -s real alias
for path in alias alias/out "$PWD/alias/child/out"; do
  reject 'symlink component' build -output "$path"
done
ln -s public assets
reject 'symlink component' check -public assets/
reject 'symlink component' check -public assets/.
ln -s ../content/blog/preview.md public/leak.md
reject 'symlink in public' check
rm public/leak.md
ln -s atlas.md content/blog/linked.md
reject 'expected regular blog post' check
rm content/blog/linked.md

ln -s content/blog/injected.md .bitz-publish.lock
reject 'stale lock' build
test ! -e content/blog/injected.md
test -L .bitz-publish.lock
rm .bitz-publish.lock
echo precious >.bitz-publish.lock
reject 'stale lock' build
grep -Fxq precious .bitz-publish.lock
rm .bitz-publish.lock

# Root can write through directory permissions. Exercise these as a normal user.
if (( EUID != 0 )); then
  mkdir -p readonly old/locked
  cp pages/.bitz-output old/
  touch old/locked/file
  chmod 555 readonly old/locked
  reject 'Build failed' build -output readonly/pages
  "$bitz" build -output old 2>stderr
  grep -Fq 'Warning: published site successfully, but failed to clean up backup directory' stderr
  diff -r published old
fi

# Read the assigned loopback port from the running server. A FIFO lets us
# wait for the startup banner without guessing a port or a startup delay.
mkfifo ready
"$bitz" serve -port 0 >ready &
server_pid=$!
IFS= read -r -t 15 banner <ready
[[ $banner =~ http://127[.]0[.]0[.]1:([0-9]+)/ ]]
port=${BASH_REMATCH[1]}
reject 'could not listen' serve -port "$port"
reject 'expected a bitz build' serve -port "$port" -output content
reject 'symlink component' serve -port "$port" -output alias

request() {
  local expected=$1 path=$2 actual
  shift 2
  actual=$(curl --disable --noproxy '*' --silent --show-error --max-time 10 \
    --dump-header headers --output body --write-out '%{http_code}' "$@" "http://127.0.0.1:$port$path")
  if [[ $actual != "$expected" ]]; then
    printf 'Expected HTTP %s for %s, got %s\n' "$expected" "$path" "$actual" >&2
    cat headers >&2
    exit 1
  fi
}

request 200 /
cmp body pages/index.html
request 200 / --head
grep -Eiq "^content-length: $(wc -c <pages/index.html | tr -d '[:space:]')[[:space:]]*$" headers
request 308 '/blog?sort=new'
grep -Fiq 'location: /blog/?sort=new' headers
request 404 /missing
cmp body pages/404.html
request 403 / -H 'Host: example.org'
request 400 /.bitz-output
request 404 /blog/preview/
"$bitz" build -drafts
request 200 /blog/preview/
cmp body pages/blog/preview/index.html
"$bitz" build
request 404 /blog/preview/
mv pages saved
mkdir pages
echo 'unrelated' >pages/index.html
request 404 /
rm pages/index.html
rmdir pages
mv saved pages
request 200 /
cmp body published/index.html
echo 'CLI integration tests passed'
