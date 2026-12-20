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

let check_unique_destinations artifacts =
  let duplicates =
    List.fold
      artifacts
      ~init:(Rel_path.Set.empty, Rel_path.Set.empty)
      ~f:(fun (seen, dups) artifact ->
        let dest = destination artifact in
        if Set.mem seen dest then seen, Set.add dups dest else Set.add seen dest, dups)
    |> snd
    |> Set.to_list
  in
  if List.is_empty duplicates
  then Ok ()
  else
    Or_error.error_s
      [%message "output path collision detected" (duplicates : Rel_path.t list)]
;;
