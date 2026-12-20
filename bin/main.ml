open! Core

let load_and_plan ~config_path ~content_dir ~public_dir ~include_drafts =
  let open Or_error.Let_syntax in
  let%bind config = Loader.read_config ~path:config_path in
  let%bind sources = Loader.read_sources ~content_dir in
  let%bind assets = Loader.read_assets ~public_dir in
  Bitz.Build.plan ~include_drafts ~config ~sources ~assets ()
;;

let common_params =
  let open Command.Let_syntax in
  let%map_open config_path =
    flag
      "-config"
      (optional_with_default "site.sexp" string)
      ~doc:"PATH Site configuration sexp file (default: site.sexp)"
  and content_dir =
    flag
      "-content"
      (optional_with_default "content" string)
      ~doc:"DIR Content directory containing blog/ (default: content)"
  and public_dir =
    flag
      "-public"
      (optional_with_default "public" string)
      ~doc:"DIR Static assets directory copied to output root (default: public)"
  and include_drafts = flag "-drafts" no_arg ~doc:"Include draft posts in output" in
  config_path, content_dir, public_dir, include_drafts
;;

let build_command =
  Command.basic
    ~summary:"Validate content and publish the static site into an output directory"
    (let open Command.Let_syntax in
     let%map_open config_path, content_dir, public_dir, include_drafts = common_params
     and output_dir =
       flag
         "-output"
         (optional_with_default "pages" string)
         ~doc:"DIR Target static pages directory (default: pages)"
     and force =
       flag
         "-force"
         no_arg
         ~doc:
           "Allow replacing an existing non-empty directory without a .bitz-output marker"
     in
     fun () ->
       let result =
         let open Or_error.Let_syntax in
         let%bind plan =
           load_and_plan ~config_path ~content_dir ~public_dir ~include_drafts
         in
         let protected_paths = [ config_path; content_dir; public_dir ] in
         let%map warnings =
           Writer.publish ~output_dir ~protected_paths ~force plan.artifacts
         in
         plan.summary, warnings
       in
       match result with
       | Ok (summary, warnings) ->
         List.iter warnings ~f:(fun msg -> eprintf "Warning: %s\n" msg);
         printf
           "Built site into %s (%d posts, %d articles, %d generated, %d assets)\n"
           output_dir
           summary.published_posts
           summary.article_pages
           summary.generated_files
           summary.copied_assets
       | Error err ->
         eprintf "Build failed:\n%s\n" (Error.to_string_hum err);
         exit 1)
;;

let check_command =
  Command.basic
    ~summary:"Validate configuration, frontmatter, and build plan without writing files"
    (let open Command.Let_syntax in
     let%map_open config_path, content_dir, public_dir, include_drafts = common_params in
     fun () ->
       match load_and_plan ~config_path ~content_dir ~public_dir ~include_drafts with
       | Ok plan ->
         let s = plan.summary in
         printf
           "Check passed (%d posts, %d articles, %d generated, %d assets)\n"
           s.published_posts
           s.article_pages
           s.generated_files
           s.copied_assets
       | Error err ->
         eprintf "Check failed:\n%s\n" (Error.to_string_hum err);
         exit 1)
;;

let command =
  Command.group
    ~summary:"What the Bitz static site generator"
    [ "build", build_command; "check", check_command ]
;;

let () = Command_unix.run command
