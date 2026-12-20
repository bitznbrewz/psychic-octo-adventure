open! Core

(** RSS 2.0 XML generation via [Xmlm].

    Preserves the live feed's item GUID format ([https://bitznbrewz.xyz/blog/<slug>], no
    trailing slash) and midnight-UTC [pubDate] formatting. *)

val render_rss2 : config:Config.t -> site:Site.t -> string

(** Formats a calendar [Date.t] as an RFC 2822 midnight-UTC timestamp, e.g.
    ["Sun, 12 Nov 2023 00:00:00 GMT"]. *)
val format_rfc2822_midnight_utc : Date.t -> string
