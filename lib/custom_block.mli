open! Core

(** Custom typed fenced Markdown blocks tailored to 3D printing, networking, and technical
    writing:
    - [```print-spec]: 3D printing build specification card (YAML mapping)
    - [```vlan-table]: Ubiquiti / homelab VLAN table (YAML sequence of mappings)
    - [```callout [note|tip|warning]]: styled callout aside *)

module Print_spec : sig
  type t =
    { printer : string
    ; material : string
    ; nozzle_mm : string
    ; layer_height_mm : string
    ; infill_percent : string
    ; print_time : string option
    ; filament_g : string option
    ; notes : string option
    }
  [@@deriving sexp_of]

  val parse : string -> t Or_error.t
  val render_html : t -> string
end

module Vlan_table : sig
  type row =
    { id : int
    ; name : string
    ; subnet : string
    ; gateway : string option
    ; purpose : string option
    }
  [@@deriving sexp_of]

  type t = row list [@@deriving sexp_of]

  val parse : string -> t Or_error.t
  val render_html : t -> string
end

module Callout : sig
  type kind =
    | Note
    | Tip
    | Warning
  [@@deriving compare, equal, sexp_of]

  val parse_kind : string option -> kind Or_error.t
  val render_html : kind:kind -> body_html:string -> string
end
