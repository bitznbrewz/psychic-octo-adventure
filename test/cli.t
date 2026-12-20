CLI integration tests for safe publishing, symlinks, missing inputs, and collisions.

Set up a minimal valid workspace:

  $ mkdir -p content/blog public/css public/js
  $ cat > site.sexp <<'EOF'
  > ((title "bitznbrewz blog")
  >  (description "Test blog")
  >  (base_url "https://bitznbrewz.xyz")
  >  (author "bitznbrewz"))
  > EOF
  $ touch public/css/site.css public/js/theme.js public/js/orrery.js public/favicon.svg public/favicon.ico
  $ cat > content/blog/the_struggle.md <<'EOF'
  > ---
  > external: false
  > title: "Published"
  > date: 2023-11-12
  > draft: false
  > ---
  > Hello
  > EOF
  $ cat > content/blog/secret_draft.md <<'EOF'
  > ---
  > external: false
  > title: "Secret"
  > date: 2026-01-01
  > draft: true
  > ---
  > Private
  > EOF

1. Valid check and build succeed and stamp the .bitz-output ownership marker:

  $ bitz check
  Check passed (1 posts, 1 articles, 6 generated, 5 assets)
  $ bitz build -output pages
  Built site into pages (1 posts, 1 articles, 6 generated, 5 assets)
  $ test -f pages/.bitz-output && echo "marker-present"
  marker-present

Rebuilding into an owned bitz directory succeeds without -force:

  $ bitz build -output pages
  Built site into pages (1 posts, 1 articles, 6 generated, 5 assets)

2. Unsafe destinations are rejected without touching sentinel files:

  $ mkdir -p unowned && echo "keep" > unowned/sentinel.txt
  $ bitz build -output unowned >/dev/null 2>&1; echo "exit=$?"
  exit=1
  $ cat unowned/sentinel.txt
  keep

  $ bitz build -output . >/dev/null 2>&1; echo "exit=$?"
  exit=1
  $ bitz build -output / >/dev/null 2>&1; echo "exit=$?"
  exit=1
  $ bitz build -output content >/dev/null 2>&1; echo "exit=$?"
  exit=1
  $ bitz build -output content/blog >/dev/null 2>&1; echo "exit=$?"
  exit=1
  $ bitz build -output public >/dev/null 2>&1; echo "exit=$?"
  exit=1
  $ test -f content/blog/the_struggle.md && echo "sources-intact"
  sources-intact

Passing -force intentionally replaces an unowned directory:

  $ bitz build -output unowned -force
  Built site into unowned (1 posts, 1 articles, 6 generated, 5 assets)
  $ test -f unowned/.bitz-output && echo "now-owned"
  now-owned

Symlink output target and symlink ancestor are rejected:

  $ mkdir -p real_dir
  $ ln -s real_dir sym_dir
  $ bitz build -output sym_dir >/dev/null 2>&1; echo "exit=$?"
  exit=1
  $ bitz build -output sym_dir/out >/dev/null 2>&1; echo "exit=$?"
  exit=1

3. Missing input directories fail instead of succeeding with empty output:

  $ bitz check -content missing_content >/dev/null 2>&1; echo "exit=$?"
  exit=1
  $ bitz check -public missing_public >/dev/null 2>&1; echo "exit=$?"
  exit=1

4. Symlinks inside public/ and content/blog/ are rejected:

  $ ln -s ../content/blog/secret_draft.md public/leaked.md
  $ bitz check >/dev/null 2>&1; echo "exit=$?"
  exit=1
  $ rm public/leaked.md

  $ ln -s the_struggle.md content/blog/linked.md
  $ bitz check >/dev/null 2>&1; echo "exit=$?"
  exit=1
  $ rm content/blog/linked.md

5. File-vs-directory collision (public/blog vs blog/index.html) fails check:

  $ touch public/blog
  $ bitz check >/dev/null 2>&1; echo "exit=$?"
  exit=1
  $ rm public/blog
