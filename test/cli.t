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
  Check passed (1 posts, 1 articles, 0 tags, 7 generated, 5 assets)
  $ bitz build -output pages
  Built site into pages (1 posts, 1 articles, 0 tags, 7 generated, 5 assets)
  $ test -f pages/.bitz-output && echo "marker-present"
  marker-present

Rebuilding into an owned bitz directory succeeds without -force:

  $ bitz build -output pages
  Built site into pages (1 posts, 1 articles, 0 tags, 7 generated, 5 assets)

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
  Built site into unowned (1 posts, 1 articles, 0 tags, 7 generated, 5 assets)
  $ test -f unowned/.bitz-output && echo "now-owned"
  now-owned

Symlink output target and symlink ancestor (relative and absolute) are rejected:

  $ mkdir -p real_dir/child
  $ ln -s real_dir sym_dir
  $ bitz build -output sym_dir >/dev/null 2>&1; echo "exit=$?"
  exit=1
  $ bitz build -output sym_dir/out >/dev/null 2>&1; echo "exit=$?"
  exit=1
  $ bitz build -output "$PWD/sym_dir/child/out" >/dev/null 2>&1; echo "exit=$?"
  exit=1

Case-insensitive protected input collisions and whitespace-padded paths are rejected:

  $ bitz build -output CONTENT -force >/dev/null 2>&1; echo "exit=$?"
  exit=1
  $ test -f content/blog/the_struggle.md && echo "content-still-intact"
  content-still-intact

  $ mkdir -p target && echo "safe" > target/sentinel.txt
  $ bitz build -output "target " -force >/dev/null 2>&1; echo "exit=$?"
  exit=1
  $ cat target/sentinel.txt
  safe

Symlink input roots with trailing slash or /. are rejected:

  $ ln -s public sym_public
  $ bitz check -public sym_public/ >/dev/null 2>&1; echo "exit=$?"
  exit=1
  $ bitz check -public sym_public/. >/dev/null 2>&1; echo "exit=$?"
  exit=1
  $ rm sym_public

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

6. Backup cleanup failure warns without failing a successful publish:

  $ mkdir -p ro_out/locked && echo "old" > ro_out/locked/file.txt && echo "bitz-static-site-output" > ro_out/.bitz-output
  $ chmod 555 ro_out/locked
  $ bitz build -output ro_out 2>ro_err.txt
  Built site into ro_out (1 posts, 1 articles, 0 tags, 7 generated, 5 assets)
  $ grep -q "^Warning: published site successfully, but failed to clean up backup directory" ro_err.txt && echo "warned-cleanly"
  warned-cleanly
  $ test -f ro_out/index.html && echo "new-site-live"
  new-site-live
  $ chmod -R u+w .bitz-backup-ro_out.* && rm -rf .bitz-backup-ro_out.* ro_err.txt

7. Lock safety: dangling lock symlink, pre-existing lock file, and read-only parent:

  $ ln -s content/blog/injected.md .bitz-publish.lock
  $ bitz build -output pages >/dev/null 2>&1; echo "exit=$?"
  exit=1
  $ test ! -e content/blog/injected.md && echo "no-injection"
  no-injection
  $ test -L .bitz-publish.lock && rm .bitz-publish.lock

  $ echo "precious" > .bitz-publish.lock
  $ bitz build -output pages >/dev/null 2>&1; echo "exit=$?"
  exit=1
  $ cat .bitz-publish.lock
  precious
  $ rm .bitz-publish.lock

  $ mkdir -p ro_parent && chmod 555 ro_parent
  $ bitz build -output ro_parent/pages 2>ro_parent_err.txt; echo "exit=$?"
  exit=1
  $ grep -q "^Build failed:" ro_parent_err.txt && echo "clean-error"
  clean-error
  $ chmod 755 ro_parent && rmdir ro_parent && rm ro_parent_err.txt

8. Scaffolding new draft posts with `bitz new` and checking broken links:

  $ bitz new "Core One Setup" -tags 3d-printing,ubiquiti,123,true,null -date 2026-12-20
  Created content/blog/core-one-setup.md
  $ bitz new "Core One Setup" -date 2026-12-20 >/dev/null 2>&1; echo "dup_exit=$?"
  dup_exit=1
  $ bitz check
  Check passed (1 posts, 1 articles, 0 tags, 7 generated, 5 assets)
  $ rm content/blog/core-one-setup.md

  $ bitz new "Bad Date" -date 20261220 >/dev/null 2>&1; echo "bad_date=$?"
  bad_date=1
  $ bitz new "Bad Date 2" -date 12/11/2025 >/dev/null 2>&1; echo "bad_date2=$?"
  bad_date2=1
  $ bitz new "Bad Tags" -tags "a,,b," >/dev/null 2>&1; echo "bad_tags=$?"
  bad_tags=1
  $ bitz new "Empty Tags" -tags "" >/dev/null 2>&1; echo "empty_tags=$?"
  empty_tags=1

  $ cat > content/blog/broken_link.md <<'EOF'
  > ---
  > external: false
  > title: "Broken Link Post"
  > date: 2026-12-20
  > draft: false
  > ---
  > See [missing](/blog/nope/).
  > EOF
  $ bitz check 2>link_err.txt; echo "exit=$?"
  exit=1
  $ grep -q "content/blog/broken_link.md:7 \[link\]: unknown internal destination" link_err.txt && echo "line-reported"
  line-reported
  $ rm content/blog/broken_link.md link_err.txt
