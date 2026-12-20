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
           "Built site into %s (%d posts, %d articles, %d tags, %d generated, %d assets)\n"
           output_dir
           summary.published_posts
           summary.article_pages
           summary.tag_pages
           summary.generated_files
           summary.copied_assets
       | Error err ->
         eprintf "Build failed:\n%s\n" (Error.to_string_hum err);
         exit 1)
;;

let check_command =
  Command.basic
    ~summary:"Validate configuration, frontmatter, links, and build plan without writing"
    (let open Command.Let_syntax in
     let%map_open config_path, content_dir, public_dir, include_drafts = common_params in
     fun () ->
       match load_and_plan ~config_path ~content_dir ~public_dir ~include_drafts with
       | Ok plan ->
         let s = plan.summary in
         printf
           "Check passed (%d posts, %d articles, %d tags, %d generated, %d assets)\n"
           s.published_posts
           s.article_pages
           s.tag_pages
           s.generated_files
           s.copied_assets
       | Error err ->
         eprintf "Check failed:\n%s\n" (Error.to_string_hum err);
         exit 1)
;;

let today_local () =
  let tm = Core_unix.time () |> Core_unix.localtime in
  Date.create_exn
    ~y:(tm.tm_year + 1900)
    ~m:(Month.of_int_exn (tm.tm_mon + 1))
    ~d:tm.tm_mday
;;

let parse_tags_flag = function
  | None -> Ok []
  | Some raw ->
    if String.is_empty (String.strip raw)
    then Or_error.error_string "-tags must not be empty"
    else
      raw
      |> String.split ~on:','
      |> List.mapi ~f:(fun idx part ->
        Bitz.Tag.of_string part
        |> Or_error.tag_s
             ~tag:[%message "invalid tag in -tags" (idx : int) (part : string)])
      |> Or_error.combine_errors
;;

let write_new_file_exclusive ~path ~contents =
  match Core_unix.openfile path ~mode:[ O_WRONLY; O_CREAT; O_EXCL ] ~perm:0o644 with
  | exception Core_unix.Unix_error (EEXIST, _, _) ->
    Or_error.error_s [%message "post file already exists" (path : string)]
  | exception exn ->
    Or_error.error_s [%message "failed to create post file" (path : string) (exn : exn)]
  | fd ->
    Or_error.try_with (fun () ->
      Exn.protect
        ~f:(fun () ->
          let oc = Core_unix.out_channel_of_descr fd in
          Out_channel.output_string oc contents;
          Out_channel.flush oc)
        ~finally:(fun () -> Core_unix.close fd))
;;

let new_command =
  Command.basic
    ~summary:"Scaffold a new draft blog post with today's date and a suggested slug"
    (let open Command.Let_syntax in
     let%map_open title = anon ("TITLE" %: string)
     and content_dir =
       flag
         "-content"
         (optional_with_default "content" string)
         ~doc:"DIR Content directory containing blog/ (default: content)"
     and slug_override =
       flag
         "-slug"
         (optional string)
         ~doc:"SLUG Explicit slug instead of deriving from title"
     and tags_raw =
       flag
         "-tags"
         (optional string)
         ~doc:"TAGS Comma-separated tags (e.g. ai,3d-printing,ubiquiti)"
     and date_override =
       flag
         "-date"
         (optional string)
         ~doc:"YYYY-MM-DD Explicit publication date (default: today)"
     in
     fun () ->
       let result =
         let open Or_error.Let_syntax in
         let trimmed_title = String.strip title in
         let%bind () =
           if String.is_empty trimmed_title
           then Or_error.error_string "post title must not be empty"
           else Bitz.Frontmatter.validate_yaml_text ~field:"title" trimmed_title
         in
         let%bind slug =
           match slug_override with
           | Some raw -> Bitz.Slug.of_string raw
           | None -> Bitz.Scaffold.suggest_slug trimmed_title
         and tags = parse_tags_flag tags_raw
         and date =
           match date_override with
           | None -> Ok (today_local ())
           | Some raw -> Bitz.Frontmatter.parse_iso_date ~field:"-date" raw
         in
         let%bind contents =
           Bitz.Scaffold.render_draft_post ~title:trimmed_title ~date ~tags
         in
         let blog_dir =
           Filename.concat (Path_safety.strip_trailing_slashes content_dir) "blog"
         in
         let%bind () =
           Path_safety.reject_symlink_components ~label:"blog content directory" blog_dir
         in
         let%bind () =
           match Core_unix.lstat blog_dir with
           | { st_kind = S_DIR; _ } -> Ok ()
           | _ | (exception _) ->
             Or_error.error_s
               [%message "blog content directory does not exist" (blog_dir : string)]
         in
         let file_path = Filename.concat blog_dir (Bitz.Slug.to_string slug ^ ".md") in
         let%map () = write_new_file_exclusive ~path:file_path ~contents in
         file_path
       in
       match result with
       | Ok file_path -> printf "Created %s\n" file_path
       | Error err ->
         eprintf "Failed to scaffold post:\n%s\n" (Error.to_string_hum err);
         exit 1)
;;

let command =
  Command.group
    ~summary:"bitznbrewz blog static site generator"
    [ "build", build_command; "check", check_command; "new", new_command ]
;;

let () = Command_unix.run command
