open! Core

type t = Cmarkit.Doc.t

let of_string raw = Cmarkit.Doc.of_string ~heading_auto_ids:true ~strict:false raw
let to_html_string doc = Cmarkit_html.of_doc ~safe:true doc
