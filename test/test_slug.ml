open! Core
open Expect_test_helpers_core

let%expect_test "slug validation preserves underscores and rejects invalid slugs" =
  let cases =
    [ "the_struggle"
    ; "hello-world-2026"
    ; ""
    ; "UpperCase"
    ; "-leading"
    ; "trailing_"
    ; "has/slash"
    ; "has space"
    ]
  in
  List.iter cases ~f:(fun raw ->
    print_s
      [%message (raw : string) ~result:(Bitz.Slug.of_string raw : Bitz.Slug.t Or_error.t)]);
  [%expect
    {|
    ((raw the_struggle) (result (Ok the_struggle)))
    ((raw hello-world-2026) (result (Ok hello-world-2026)))
    ((raw "") (result (Error "slug must not be empty")))
    ((raw UpperCase)
     (result (
       Error (
         "slug contains invalid characters (allowed: lowercase a-z, 0-9, '-', '_')"
         (raw UpperCase)))))
    ((raw -leading)
     (result (Error ("slug must not begin or end with '-' or '_'" (raw -leading)))))
    ((raw trailing_)
     (result (
       Error ("slug must not begin or end with '-' or '_'" (raw trailing_)))))
    ((raw has/slash)
     (result (
       Error (
         "slug contains invalid characters (allowed: lowercase a-z, 0-9, '-', '_')"
         (raw has/slash)))))
    ((raw "has space")
     (result (
       Error (
         "slug contains invalid characters (allowed: lowercase a-z, 0-9, '-', '_')"
         (raw "has space")))))
    |}]
;;

let%expect_test "rel_path rejects absolute paths and traversal segments" =
  let cases =
    [ "blog/the_struggle/index.html"
    ; ".nojekyll"
    ; ""
    ; "/etc/passwd"
    ; "blog/../secret"
    ; "blog/./index.html"
    ; "blog//index.html"
    ; "blog\\index.html"
    ]
  in
  List.iter cases ~f:(fun raw ->
    print_s
      [%message
        (raw : string) ~result:(Bitz.Rel_path.of_string raw : Bitz.Rel_path.t Or_error.t)]);
  [%expect
    {|
    ((raw blog/the_struggle/index.html)
     (result (Ok blog/the_struggle/index.html)))
    ((raw .nojekyll) (result (Ok .nojekyll)))
    ((raw "") (result (Error "relative path must not be empty")))
    ((raw /etc/passwd)
     (result (Error ("relative path must not be absolute" (raw /etc/passwd)))))
    ((raw blog/../secret)
     (result (
       Error ("relative path must not contain traversal segment" (segment ..)))))
    ((raw blog/./index.html)
     (result (
       Error ("relative path must not contain traversal segment" (segment .)))))
    ((raw blog//index.html)
     (result (Error "relative path contains an empty segment")))
    ((raw "blog\\index.html")
     (result (
       Error (
         "relative path must not contain backslashes" (raw "blog\\index.html")))))
    |}]
;;
