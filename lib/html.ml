open! Core

type attr =
  | Key_value of string * string
  | Boolean of string

type t =
  | Empty
  | Text of string
  | Raw of string
  | Fragment of t list
  | Void of
      { tag : string
      ; attrs : attr list
      }
  | Element of
      { tag : string
      ; attrs : attr list
      ; children : t list
      }

let escape_html buf s =
  String.iter s ~f:(function
    | '&' -> Buffer.add_string buf "&amp;"
    | '<' -> Buffer.add_string buf "&lt;"
    | '>' -> Buffer.add_string buf "&gt;"
    | '"' -> Buffer.add_string buf "&quot;"
    | '\'' -> Buffer.add_string buf "&#39;"
    | c -> Buffer.add_char buf c)
;;

let escape_text buf s =
  String.iter s ~f:(function
    | '&' -> Buffer.add_string buf "&amp;"
    | '<' -> Buffer.add_string buf "&lt;"
    | '>' -> Buffer.add_string buf "&gt;"
    | c -> Buffer.add_char buf c)
;;

let attr k v = Key_value (k, v)
let class_ v = attr "class" v
let id v = attr "id" v
let lang v = attr "lang" v
let charset v = attr "charset" v
let name v = attr "name" v
let content v = attr "content" v
let property v = attr "property" v
let rel v = attr "rel" v
let type_ v = attr "type" v
let title_attr v = attr "title" v
let target_blank = [ attr "target" "_blank"; attr "rel" "noopener noreferrer" ]
let aria_label v = attr "aria-label" v
let aria_hidden b = attr "aria-hidden" (Bool.to_string b)
let datetime v = attr "datetime" v
let defer = Boolean "defer"
let text s = Text s
let empty = Empty
let fragment nodes = Fragment nodes
let of_markdown md = Raw (Markdown.to_html_string md)

(* Separates localStorage access from system prefers-color-scheme fallback, and marks the
   document as JS-enabled so CSS fade-in never hides content when JS is unavailable. *)
let theme_bootstrap_js =
  {|(function(){var r=document.documentElement;r.classList.add("js");var s=null;try{s=localStorage.getItem("theme");}catch(_){}var sys=false;try{sys=window.matchMedia("(prefers-color-scheme: dark)").matches;}catch(_){}if(s==="dark"||(s!=="light"&&sys)){r.classList.add("dark");}})();|}
;;

let inline_theme_bootstrap_script () =
  Element { tag = "script"; attrs = []; children = [ Raw theme_bootstrap_js ] }
;;

let el tag ?(attrs = []) children = Element { tag; attrs; children }
let void tag attrs = Void { tag; attrs }
let html = el "html"
let head = el "head"
let body = el "body"
let title s = Element { tag = "title"; attrs = []; children = [ Text s ] }
let meta attrs = void "meta" attrs
let link ~href attrs = void "link" (attr "href" (Route.to_href href) :: attrs)
let link_canonical ~url = void "link" [ rel "canonical"; attr "href" url ]

let script_src ~src ?(attrs = []) () =
  Element
    { tag = "script"; attrs = attr "src" (Route.to_href src) :: attrs; children = [] }
;;

let header = el "header"
let nav = el "nav"
let main = el "main"
let footer = el "footer"
let section = el "section"
let article = el "article"
let div = el "div"
let h1 = el "h1"
let h2 = el "h2"
let h3 = el "h3"
let p = el "p"
let ul = el "ul"
let li = el "li"
let span = el "span"

let time ~datetime:dt ?(attrs = []) children =
  el "time" ~attrs:(datetime dt :: attrs) children
;;

let button = el "button"
let canvas = el "canvas"

let a ~href ?(attrs = []) children =
  el "a" ~attrs:(attr "href" (Route.to_href href) :: attrs) children
;;

let render_attr buf = function
  | Boolean k ->
    Buffer.add_char buf ' ';
    Buffer.add_string buf k
  | Key_value (k, v) ->
    Buffer.add_char buf ' ';
    Buffer.add_string buf k;
    Buffer.add_string buf "=\"";
    escape_html buf v;
    Buffer.add_char buf '"'
;;

let rec render_into buf = function
  | Empty -> ()
  | Text s -> escape_text buf s
  | Raw s -> Buffer.add_string buf s
  | Fragment nodes -> List.iter nodes ~f:(render_into buf)
  | Void { tag; attrs } ->
    Buffer.add_char buf '<';
    Buffer.add_string buf tag;
    List.iter attrs ~f:(render_attr buf);
    Buffer.add_char buf '>'
  | Element { tag; attrs; children } ->
    Buffer.add_char buf '<';
    Buffer.add_string buf tag;
    List.iter attrs ~f:(render_attr buf);
    Buffer.add_char buf '>';
    List.iter children ~f:(render_into buf);
    Buffer.add_string buf "</";
    Buffer.add_string buf tag;
    Buffer.add_char buf '>'
;;

let render node =
  let buf = Buffer.create 256 in
  render_into buf node;
  Buffer.contents buf
;;

let render_document node =
  let buf = Buffer.create 1024 in
  Buffer.add_string buf "<!DOCTYPE html>\n";
  render_into buf node;
  Buffer.add_char buf '\n';
  Buffer.contents buf
;;
