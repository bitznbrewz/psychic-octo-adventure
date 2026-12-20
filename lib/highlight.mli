open! Core

(** Build-time pure-OCaml syntax highlighting for fenced code blocks.

    Behind this interface we can later swap in TextMate grammars (e.g. [hilite]) without
    touching Markdown parsing or templates. All output is strictly HTML-escaped. *)

val render_code_block : language:string option -> code:string -> string
