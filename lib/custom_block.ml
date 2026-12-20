open! Core

let escape_html s =
  let buf = Buffer.create (String.length s) in
  String.iter s ~f:(function
    | '&' -> Buffer.add_string buf "&amp;"
    | '<' -> Buffer.add_string buf "&lt;"
    | '>' -> Buffer.add_string buf "&gt;"
    | '"' -> Buffer.add_string buf "&quot;"
    | '\'' -> Buffer.add_string buf "&#39;"
    | c -> Buffer.add_char buf c);
  Buffer.contents buf
;;

let format_number f = if Float.is_integer f then sprintf "%.0f" f else sprintf "%g" f

let parse_yaml_mapping raw =
  let open Or_error.Let_syntax in
  match%bind Frontmatter.parse_single_yaml_value raw with
  | `O pairs ->
    List.fold_result pairs ~init:String.Map.empty ~f:(fun acc (k, v) ->
      match Map.add acc ~key:k ~data:v with
      | `Ok m -> Ok m
      | `Duplicate ->
        Or_error.error_s [%message "duplicate key in block" ~key:(k : string)])
  | _ -> Or_error.error_string "expected YAML key-value mapping"
;;

let req_string map key =
  match Map.find map key with
  | Some (`String s) ->
    let open Or_error.Let_syntax in
    let trimmed = String.strip s in
    if String.is_empty trimmed
    then Or_error.error_s [%message "field must not be empty" (key : string)]
    else (
      let%map () = Frontmatter.validate_xml_utf8 ~field:key trimmed in
      trimmed)
  | None | Some `Null ->
    Or_error.error_s [%message "missing required field" (key : string)]
  | Some _ -> Or_error.error_s [%message "expected string value" (key : string)]
;;

let opt_string map key =
  match Map.find map key with
  | None | Some `Null -> Ok None
  | Some (`String s) ->
    let open Or_error.Let_syntax in
    let trimmed = String.strip s in
    if String.is_empty trimmed
    then Ok None
    else (
      let%map () = Frontmatter.validate_xml_utf8 ~field:key trimmed in
      Some trimmed)
  | Some _ -> Or_error.error_s [%message "expected string value" (key : string)]
;;

let req_positive_float map key =
  match Map.find map key with
  | Some (`Float f) when Float.is_finite f && Float.(f > 0.0) -> Ok f
  | Some (`Float f) ->
    Or_error.error_s
      [%message "expected finite positive number" (key : string) (f : float)]
  | None | Some `Null ->
    Or_error.error_s [%message "missing required field" (key : string)]
  | Some _ -> Or_error.error_s [%message "expected numeric value" (key : string)]
;;

let opt_positive_float map key =
  match Map.find map key with
  | None | Some `Null -> Ok None
  | Some (`Float f) when Float.is_finite f && Float.(f > 0.0) -> Ok (Some f)
  | Some (`Float f) ->
    Or_error.error_s
      [%message "expected finite positive number" (key : string) (f : float)]
  | Some _ -> Or_error.error_s [%message "expected numeric value" (key : string)]
;;

let req_percentage map key =
  match Map.find map key with
  | Some (`Float f) when Float.is_finite f && Float.(f >= 0.0 && f <= 100.0) -> Ok f
  | Some (`Float f) ->
    Or_error.error_s
      [%message "expected finite percentage in range 0..100" (key : string) (f : float)]
  | None | Some `Null ->
    Or_error.error_s [%message "missing required field" (key : string)]
  | Some _ -> Or_error.error_s [%message "expected numeric value" (key : string)]
;;

module Print_spec = struct
  type t =
    { printer : string
    ; material : string
    ; nozzle_mm : float
    ; layer_height_mm : float
    ; infill_percent : float
    ; print_time : string option
    ; filament_g : float option
    ; notes : string option
    }
  [@@deriving sexp_of]

  let parse raw =
    let open Or_error.Let_syntax in
    let%bind map =
      parse_yaml_mapping raw |> Or_error.tag ~tag:"invalid print-spec block"
    in
    let%map printer = req_string map "printer"
    and material = req_string map "material"
    and nozzle_mm = req_positive_float map "nozzle_mm"
    and layer_height_mm = req_positive_float map "layer_height_mm"
    and infill_percent = req_percentage map "infill_percent"
    and print_time = opt_string map "print_time"
    and filament_g = opt_positive_float map "filament_g"
    and notes = opt_string map "notes" in
    { printer
    ; material
    ; nozzle_mm
    ; layer_height_mm
    ; infill_percent
    ; print_time
    ; filament_g
    ; notes
    }
  ;;

  let render_item label value =
    sprintf
      "<div class=\"spec-item\"><dt>%s</dt><dd>%s</dd></div>"
      (escape_html label)
      (escape_html value)
  ;;

  let render_html t =
    let items =
      [ Some (render_item "Printer" t.printer)
      ; Some (render_item "Material" t.material)
      ; Some (render_item "Nozzle" (format_number t.nozzle_mm ^ " mm"))
      ; Some (render_item "Layer height" (format_number t.layer_height_mm ^ " mm"))
      ; Some (render_item "Infill" (format_number t.infill_percent ^ "%"))
      ; Option.map t.print_time ~f:(render_item "Print time")
      ; Option.map t.filament_g ~f:(fun g ->
          render_item "Filament" (format_number g ^ " g"))
      ]
      |> List.filter_opt
      |> String.concat ~sep:""
    in
    let notes_html =
      match t.notes with
      | None -> ""
      | Some notes -> sprintf "<p class=\"spec-notes\">%s</p>" (escape_html notes)
    in
    sprintf
      "<aside class=\"print-spec-card\" aria-label=\"3D Print Specification\"><div \
       class=\"spec-card-header\">3D Print Spec</div><dl \
       class=\"spec-grid\">%s</dl>%s</aside>\n"
      items
      notes_html
  ;;
end

module Vlan_table = struct
  type row =
    { id : int
    ; name : string
    ; subnet : string
    ; gateway : string option
    ; purpose : string option
    }
  [@@deriving sexp_of]

  type t = row list [@@deriving sexp_of]

  let parse_vlan_id ~idx = function
    | Some (`Float f) ->
      if Float.is_finite f && Float.is_integer f && Float.(f >= 1.0 && f <= 4094.0)
      then Ok (Float.to_int f)
      else
        Or_error.error_s
          [%message "VLAN id must be an integer in range 1..4094" (idx : int) (f : float)]
    | _ -> Or_error.error_s [%message "missing or invalid integer VLAN id" (idx : int)]
  ;;

  let parse_row idx = function
    | `O pairs ->
      let open Or_error.Let_syntax in
      let%bind map =
        List.fold_result pairs ~init:String.Map.empty ~f:(fun acc (k, v) ->
          match Map.add acc ~key:k ~data:v with
          | `Ok m -> Ok m
          | `Duplicate ->
            Or_error.error_s
              [%message "duplicate key in VLAN row" (idx : int) ~key:(k : string)])
      in
      let%map id = parse_vlan_id ~idx (Map.find map "id")
      and name = req_string map "name"
      and subnet = req_string map "subnet"
      and gateway = opt_string map "gateway"
      and purpose = opt_string map "purpose" in
      { id; name; subnet; gateway; purpose }
    | _ -> Or_error.error_s [%message "VLAN entry must be a YAML mapping" (idx : int)]
  ;;

  let parse raw =
    let open Or_error.Let_syntax in
    match%bind
      Frontmatter.parse_single_yaml_value raw
      |> Or_error.tag ~tag:"invalid YAML in vlan-table block"
    with
    | `A items ->
      if List.is_empty items
      then Or_error.error_string "vlan-table block must contain at least one VLAN entry"
      else List.mapi items ~f:parse_row |> Or_error.combine_errors
    | _ -> Or_error.error_string "vlan-table block must be a YAML list of VLAN entries"
  ;;

  let render_html rows =
    let has_gateway = List.exists rows ~f:(fun r -> Option.is_some r.gateway) in
    let has_purpose = List.exists rows ~f:(fun r -> Option.is_some r.purpose) in
    let header_cells =
      [ "<th>VLAN</th>"; "<th>Name</th>"; "<th>Subnet</th>" ]
      @ (if has_gateway then [ "<th>Gateway</th>" ] else [])
      @ if has_purpose then [ "<th>Purpose</th>" ] else []
    in
    let body_rows =
      List.map rows ~f:(fun r ->
        let cells =
          [ sprintf "<td><code>%d</code></td>" r.id
          ; sprintf "<td>%s</td>" (escape_html r.name)
          ; sprintf "<td><code>%s</code></td>" (escape_html r.subnet)
          ]
          @ (if has_gateway
             then
               [ sprintf
                   "<td><code>%s</code></td>"
                   (escape_html (Option.value r.gateway ~default:"—"))
               ]
             else [])
          @
          if has_purpose
          then
            [ sprintf "<td>%s</td>" (escape_html (Option.value r.purpose ~default:"")) ]
          else []
        in
        sprintf "<tr>%s</tr>" (String.concat cells ~sep:""))
      |> String.concat ~sep:""
    in
    sprintf
      "<div class=\"vlan-card\"><div class=\"spec-card-header\">Network \
       VLANs</div><table><thead><tr>%s</tr></thead><tbody>%s</tbody></table></div>\n"
      (String.concat header_cells ~sep:"")
      body_rows
  ;;
end

module Callout = struct
  type kind =
    | Note
    | Tip
    | Warning
  [@@deriving compare, equal, sexp_of]

  let parse_kind = function
    | None -> Ok Note
    | Some s ->
      (match String.strip s |> String.lowercase with
       | "" | "note" -> Ok Note
       | "tip" -> Ok Tip
       | "warning" | "warn" -> Ok Warning
       | other ->
         Or_error.error_s
           [%message
             "unknown callout kind (expected note, tip, or warning)" (other : string)])
  ;;

  let kind_meta = function
    | Note -> "note", "Note"
    | Tip -> "tip", "Tip"
    | Warning -> "warning", "Warning"
  ;;

  let render_html ~kind ~body_html =
    let css_name, label = kind_meta kind in
    sprintf
      "<aside class=\"callout callout-%s\"><div class=\"callout-title\">%s</div><div \
       class=\"callout-body\">%s</div></aside>\n"
      css_name
      label
      body_html
  ;;
end
