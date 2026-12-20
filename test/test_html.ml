open! Core

let%expect_test "html escaping protects text and attribute contexts" =
  let open Bitz.Html in
  let slug = Bitz.Slug.of_string "the_struggle" |> Or_error.ok_exn in
  let node =
    div
      ~attrs:[ class_ {|card "quoted" & <unsafe>|} ]
      [ a ~href:(Bitz.Route.Article slug) [ text {|OCaml <HTML> & "printing"|} ] ]
  in
  print_endline (render node);
  [%expect
    {| <div class="card &quot;quoted&quot; &amp; &lt;unsafe&gt;"><a href="/blog/the_struggle/">OCaml &lt;HTML&gt; &amp; "printing"</a></div> |}]
;;
