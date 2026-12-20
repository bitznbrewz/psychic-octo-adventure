open! Core
open Base_quickcheck

let gen_alnum =
  Generator.of_list
    (List.init 26 ~f:(fun i -> Char.of_int_exn (Char.to_int 'a' + i))
     @ List.init 10 ~f:(fun i -> Char.of_int_exn (Char.to_int '0' + i)))
;;

let gen_slug_char = Generator.union [ gen_alnum; Generator.of_list [ '-'; '_' ] ]

let gen_valid_slug_string =
  let open Generator.Let_syntax in
  let%bind first = gen_alnum
  and mid = Generator.list_with_length ~length:4 gen_slug_char
  and last = gen_alnum in
  return (String.of_char_list (first :: (mid @ [ last ])))
;;

let gen_title_with_alnum =
  let open Generator.Let_syntax in
  let%bind prefix =
    Generator.string_of (Generator.of_list [ ' '; '!'; '-'; ':'; 'A'; 'b'; '3' ])
  and core = gen_alnum
  and suffix = Generator.string_of (Generator.of_list [ ' '; '?'; '_'; 'X'; 'y'; '9' ]) in
  return (prefix ^ String.of_char core ^ suffix)
;;

let decode_basic_html_entities s =
  s
  |> String.substr_replace_all ~pattern:"&lt;" ~with_:"<"
  |> String.substr_replace_all ~pattern:"&gt;" ~with_:">"
  |> String.substr_replace_all ~pattern:"&amp;" ~with_:"&"
;;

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
    "Quickcheck: slugs round-trip and distinct slugs produce distinct output paths"
  =
  Test.run_exn
    (module struct
      type t = string * string [@@deriving quickcheck, sexp_of]

      let quickcheck_generator =
        Generator.both gen_valid_slug_string gen_valid_slug_string
      ;;
    end)
    ~f:(fun (s1, s2) ->
      let slug1 = Bitz.Slug.of_string s1 |> Or_error.ok_exn in
      let slug2 = Bitz.Slug.of_string s2 |> Or_error.ok_exn in
      let rt1 = Bitz.Slug.to_string slug1 |> Bitz.Slug.of_string |> Or_error.ok_exn in
      assert (Bitz.Slug.equal slug1 rt1);
      if not (Bitz.Slug.equal slug1 slug2)
      then (
        let p1 =
          Bitz.Route.to_output_path (Bitz.Route.Article slug1) |> Option.value_exn
        in
        let p2 =
          Bitz.Route.to_output_path (Bitz.Route.Article slug2) |> Option.value_exn
        in
        assert (not (Bitz.Rel_path.equal p1 p2))));
  print_endline "ok";
  [%expect {| ok |}]
;;

let%expect_test "Quickcheck: Scaffold.suggest_slug is idempotent" =
  Test.run_exn
    (module struct
      type t = string [@@deriving quickcheck, sexp_of]

      let quickcheck_generator = gen_title_with_alnum
    end)
    ~f:(fun title ->
      let slug1 = Bitz.Scaffold.suggest_slug title |> Or_error.ok_exn in
      let slug2 =
        Bitz.Scaffold.suggest_slug (Bitz.Slug.to_string slug1) |> Or_error.ok_exn
      in
      assert (Bitz.Slug.equal slug1 slug2));
  print_endline "ok";
  [%expect {| ok |}]
;;

let gen_valid_tag_string =
  let open Generator.Let_syntax in
  let%bind first = gen_alnum
  and mid = Generator.list_with_length ~length:3 gen_alnum
  and last = gen_alnum in
  return (String.of_char_list (first :: (mid @ [ last ])))
;;

let%expect_test
    "Quickcheck: every valid tag round-trips through Scaffold.render_draft_post"
  =
  Test.run_exn
    (module struct
      type t = string list [@@deriving quickcheck, sexp_of]

      let quickcheck_generator = Generator.list_with_length ~length:3 gen_valid_tag_string
    end)
    ~f:(fun raw_tags ->
      let tags =
        List.map raw_tags ~f:(fun s -> Bitz.Tag.of_string s |> Or_error.ok_exn)
      in
      let expected = List.dedup_and_sort tags ~compare:Bitz.Tag.compare in
      let contents =
        Bitz.Scaffold.render_draft_post
          ~title:"Property Post"
          ~date:(Date.of_string "2026-12-20")
          ~tags
        |> Or_error.ok_exn
      in
      let parsed =
        Bitz.Post.of_source
          { Bitz.Source.path =
              Bitz.Rel_path.of_string "content/blog/prop.md" |> Or_error.ok_exn
          ; slug_raw = "prop"
          ; contents
          }
        |> Or_error.ok_exn
      in
      assert (List.equal Bitz.Tag.equal expected (Bitz.Post.tags parsed)));
  print_endline "ok";
  [%expect {| ok |}]
;;

let%expect_test "Quickcheck: Rel_path rejects traversal and leading slashes" =
  Test.run_exn
    (module struct
      type t = string [@@deriving quickcheck, sexp_of]

      let quickcheck_generator = gen_valid_slug_string
    end)
    ~f:(fun seg ->
      assert (Or_error.is_error (Bitz.Rel_path.of_string ("/" ^ seg)));
      assert (Or_error.is_error (Bitz.Rel_path.of_string (seg ^ "/../other")));
      let ok_path =
        Bitz.Rel_path.of_segments [ "blog"; seg; "index.html" ] |> Or_error.ok_exn
      in
      assert (not (String.is_prefix (Bitz.Rel_path.to_string ok_path) ~prefix:"/")));
  print_endline "ok";
  [%expect {| ok |}]
;;

let%expect_test "Quickcheck: Html.text escapes angle brackets and round-trips cleanly" =
  Test.run_exn
    (module struct
      type t = string [@@deriving quickcheck, sexp_of]
    end)
    ~f:(fun raw ->
      let rendered = Bitz.Html.text raw |> Bitz.Html.render in
      assert (not (String.mem rendered '<'));
      assert (not (String.mem rendered '>'));
      assert (String.equal (decode_basic_html_entities rendered) raw));
  print_endline "ok";
  [%expect {| ok |}]
;;

let%expect_test
    "Quickcheck: drafts never leak and input permutation leaves build output \
     byte-for-byte identical"
  =
  let make_source ~slug ~day ~draft ~tag =
    { Bitz.Source.path =
        Bitz.Rel_path.of_segments [ "content"; "blog"; slug ^ ".md" ] |> Or_error.ok_exn
    ; slug_raw = slug
    ; contents =
        sprintf
          "---\n\
           external: false\n\
           title: \"Post %s\"\n\
           date: 2026-01-%02d\n\
           draft: %b\n\
           tags: [%s]\n\
           ---\n\
           Body for %s.\n"
          slug
          day
          draft
          tag
          slug
    }
  in
  let base_sources =
    [ make_source ~slug:"alpha" ~day:10 ~draft:false ~tag:"ocaml"
    ; make_source ~slug:"beta" ~day:12 ~draft:false ~tag:"ai"
    ; make_source ~slug:"gamma" ~day:12 ~draft:false ~tag:"ocaml"
    ; make_source ~slug:"secret_draft" ~day:15 ~draft:true ~tag:"secret-tag"
    ]
  in
  let baseline =
    Bitz.Build.plan ~config:sample_config ~sources:base_sources ~assets:required_assets ()
    |> Or_error.ok_exn
  in
  (* Draft must never appear in any generated file *)
  List.iter baseline.artifacts ~f:(function
    | Bitz.Artifact.Copy _ -> ()
    | Bitz.Artifact.Generated { path; contents } ->
      assert (not (String.is_substring (Bitz.Rel_path.to_string path) ~substring:"secret"));
      assert (not (String.is_substring contents ~substring:"secret_draft"));
      assert (not (String.is_substring contents ~substring:"secret-tag")));
  Test.run_exn
    (module struct
      type t = int list [@@deriving quickcheck, sexp_of]

      let quickcheck_generator =
        Generator.list_with_length ~length:(List.length base_sources) Generator.int
      ;;
    end)
    ~f:(fun keys ->
      let permuted_sources =
        List.zip_exn keys base_sources
        |> List.sort ~compare:(fun (k1, _) (k2, _) -> Int.compare k1 k2)
        |> List.map ~f:snd
      in
      let permuted_assets = List.rev required_assets in
      let plan =
        Bitz.Build.plan
          ~config:sample_config
          ~sources:permuted_sources
          ~assets:permuted_assets
          ()
        |> Or_error.ok_exn
      in
      assert (List.equal Bitz.Artifact.equal baseline.artifacts plan.artifacts));
  print_endline "ok";
  [%expect {| ok |}]
;;
