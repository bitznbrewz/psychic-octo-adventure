open! Core

type t =
  | Generated of
      { path : Rel_path.t
      ; contents : string
      }
  | Copy of
      { source_path : string
      ; destination : Rel_path.t
      }
[@@deriving compare, equal, sexp_of]

let destination = function
  | Generated { path; _ } -> path
  | Copy { destination; _ } -> destination
;;

let parent_prefixes rel_path =
  let segs = Rel_path.segments rel_path in
  let rec loop acc prefix = function
    | [] | [ _ ] -> List.rev acc
    | seg :: rest ->
      let next = if String.is_empty prefix then seg else prefix ^ "/" ^ seg in
      loop (next :: acc) next rest
  in
  loop [] "" segs
;;

let check_unique_destinations artifacts =
  let exact_dups, case_conflicts, files_lower, dirs_lower =
    List.fold
      artifacts
      ~init:(Rel_path.Set.empty, String.Map.empty, String.Map.empty, String.Map.empty)
      ~f:(fun (exact_seen, case_seen, exact_dups_acc, dirs_acc) artifact ->
        let dest = destination artifact in
        let dest_str = Rel_path.to_string dest in
        let dest_lower = String.lowercase dest_str in
        let exact_dups_acc =
          if Set.mem exact_seen dest
          then Map.set exact_dups_acc ~key:dest_str ~data:dest
          else exact_dups_acc
        in
        let case_seen = Map.add_multi case_seen ~key:dest_lower ~data:dest in
        let dirs_acc =
          List.fold (parent_prefixes dest) ~init:dirs_acc ~f:(fun acc prefix ->
            Map.add_multi acc ~key:(String.lowercase prefix) ~data:dest)
        in
        Set.add exact_seen dest, case_seen, exact_dups_acc, dirs_acc)
  in
  ignore exact_dups;
  let exact_duplicates = Map.data files_lower |> List.sort ~compare:Rel_path.compare in
  let case_collisions =
    Map.to_alist case_conflicts
    |> List.filter_map ~f:(fun (_lower, paths) ->
      let unique_paths = List.dedup_and_sort paths ~compare:Rel_path.compare in
      if List.length unique_paths > 1 then Some unique_paths else None)
  in
  let prefix_conflicts =
    Map.to_alist case_conflicts
    |> List.filter_map ~f:(fun (file_lower, file_paths) ->
      match Map.find dirs_lower file_lower with
      | None -> None
      | Some child_paths ->
        Some
          ( List.dedup_and_sort file_paths ~compare:Rel_path.compare
          , List.dedup_and_sort child_paths ~compare:Rel_path.compare ))
  in
  let errors =
    [ (if List.is_empty exact_duplicates
       then None
       else
         Some
           (Error.create_s
              [%message
                "output path collision detected" (exact_duplicates : Rel_path.t list)]))
    ; (if List.is_empty case_collisions
       then None
       else
         Some
           (Error.create_s
              [%message
                "case-insensitive output path collision detected"
                  (case_collisions : Rel_path.t list list)]))
    ; (if List.is_empty prefix_conflicts
       then None
       else
         Some
           (Error.create_s
              [%message
                "output file-vs-directory prefix collision detected"
                  (prefix_conflicts : (Rel_path.t list * Rel_path.t list) list)]))
    ]
    |> List.filter_opt
  in
  match errors with
  | [] -> Ok ()
  | [ err ] -> Error err
  | many -> Error (Error.of_list many)
;;
