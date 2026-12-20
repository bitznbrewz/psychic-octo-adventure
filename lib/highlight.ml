open! Core

let escape_into buf s =
  String.iter s ~f:(function
    | '&' -> Buffer.add_string buf "&amp;"
    | '<' -> Buffer.add_string buf "&lt;"
    | '>' -> Buffer.add_string buf "&gt;"
    | '"' -> Buffer.add_string buf "&quot;"
    | '\'' -> Buffer.add_string buf "&#39;"
    | c -> Buffer.add_char buf c)
;;

let add_span buf cls text =
  Buffer.add_string buf "<span class=\"";
  Buffer.add_string buf cls;
  Buffer.add_string buf "\">";
  escape_into buf text;
  Buffer.add_string buf "</span>"
;;

let ocaml_keywords =
  String.Set.of_list
    [ "and"
    ; "as"
    ; "assert"
    ; "begin"
    ; "class"
    ; "constraint"
    ; "do"
    ; "done"
    ; "downto"
    ; "else"
    ; "end"
    ; "exception"
    ; "external"
    ; "false"
    ; "for"
    ; "fun"
    ; "function"
    ; "functor"
    ; "if"
    ; "in"
    ; "include"
    ; "inherit"
    ; "initializer"
    ; "lazy"
    ; "let"
    ; "match"
    ; "method"
    ; "module"
    ; "mutable"
    ; "new"
    ; "nonrec"
    ; "object"
    ; "of"
    ; "open"
    ; "or"
    ; "private"
    ; "rec"
    ; "sig"
    ; "struct"
    ; "then"
    ; "to"
    ; "true"
    ; "try"
    ; "type"
    ; "val"
    ; "virtual"
    ; "when"
    ; "while"
    ; "with"
    ]
;;

let python_keywords =
  String.Set.of_list
    [ "and"
    ; "as"
    ; "assert"
    ; "async"
    ; "await"
    ; "break"
    ; "class"
    ; "continue"
    ; "def"
    ; "del"
    ; "elif"
    ; "else"
    ; "except"
    ; "False"
    ; "finally"
    ; "for"
    ; "from"
    ; "global"
    ; "if"
    ; "import"
    ; "in"
    ; "is"
    ; "lambda"
    ; "None"
    ; "nonlocal"
    ; "not"
    ; "or"
    ; "pass"
    ; "raise"
    ; "return"
    ; "True"
    ; "try"
    ; "while"
    ; "with"
    ; "yield"
    ]
;;

let js_keywords =
  String.Set.of_list
    [ "async"
    ; "await"
    ; "break"
    ; "case"
    ; "catch"
    ; "class"
    ; "const"
    ; "continue"
    ; "default"
    ; "else"
    ; "enum"
    ; "export"
    ; "extends"
    ; "false"
    ; "finally"
    ; "for"
    ; "from"
    ; "function"
    ; "if"
    ; "implements"
    ; "import"
    ; "in"
    ; "interface"
    ; "let"
    ; "new"
    ; "null"
    ; "of"
    ; "return"
    ; "static"
    ; "switch"
    ; "this"
    ; "throw"
    ; "true"
    ; "try"
    ; "type"
    ; "typeof"
    ; "undefined"
    ; "var"
    ; "void"
    ; "while"
    ]
;;

let bash_keywords =
  String.Set.of_list
    [ "case"
    ; "do"
    ; "done"
    ; "elif"
    ; "else"
    ; "esac"
    ; "export"
    ; "fi"
    ; "for"
    ; "function"
    ; "if"
    ; "in"
    ; "local"
    ; "return"
    ; "set"
    ; "then"
    ; "until"
    ; "while"
    ]
;;

let is_ident_start c = Char.is_alpha c || Char.equal c '_'
let is_ident_cont c = Char.is_alphanum c || Char.equal c '_' || Char.equal c '\''

let scan_quoted s ~pos ~quote =
  let len = String.length s in
  let rec loop i =
    if i >= len
    then len
    else if Char.equal s.[i] '\\' && i + 1 < len
    then loop (i + 2)
    else if Char.equal s.[i] quote
    then i + 1
    else loop (i + 1)
  in
  loop (pos + 1)
;;

let scan_number s ~pos =
  let len = String.length s in
  let rec loop i =
    if i >= len
    then len
    else (
      match s.[i] with
      | '0' .. '9' | '.' | '_' | 'x' | 'X' | 'a' .. 'f' | 'A' .. 'F' -> loop (i + 1)
      | _ -> i)
  in
  loop pos
;;

let scan_ident s ~pos =
  let len = String.length s in
  let rec loop i = if i < len && is_ident_cont s.[i] then loop (i + 1) else i in
  loop pos
;;

let scan_to_eol s ~pos =
  match String.index_from s pos '\n' with
  | Some idx -> idx
  | None -> String.length s
;;

let scan_ocaml_comment s ~pos =
  let len = String.length s in
  let rec loop i depth =
    if i >= len
    then len
    else if i + 1 < len && Char.equal s.[i] '(' && Char.equal s.[i + 1] '*'
    then loop (i + 2) (depth + 1)
    else if i + 1 < len && Char.equal s.[i] '*' && Char.equal s.[i + 1] ')'
    then if depth = 1 then i + 2 else loop (i + 2) (depth - 1)
    else loop (i + 1) depth
  in
  loop (pos + 2) 1
;;

let highlight_ocaml buf s =
  let len = String.length s in
  let rec loop i =
    if i >= len
    then ()
    else if i + 1 < len && Char.equal s.[i] '(' && Char.equal s.[i + 1] '*'
    then (
      let j = scan_ocaml_comment s ~pos:i in
      add_span buf "tok-com" (String.sub s ~pos:i ~len:(j - i));
      loop j)
    else if Char.equal s.[i] '"'
    then (
      let j = scan_quoted s ~pos:i ~quote:'"' in
      add_span buf "tok-str" (String.sub s ~pos:i ~len:(j - i));
      loop j)
    else if Char.is_digit s.[i]
    then (
      let j = scan_number s ~pos:i in
      add_span buf "tok-num" (String.sub s ~pos:i ~len:(j - i));
      loop j)
    else if is_ident_start s.[i]
    then (
      let j = scan_ident s ~pos:i in
      let word = String.sub s ~pos:i ~len:(j - i) in
      if Set.mem ocaml_keywords word
      then add_span buf "tok-kw" word
      else if Char.is_uppercase word.[0]
      then add_span buf "tok-type" word
      else escape_into buf word;
      loop j)
    else (
      escape_into buf (String.of_char s.[i]);
      loop (i + 1))
  in
  loop 0
;;

let highlight_generic ~keywords ~line_comment ~allow_single_quote buf s =
  let len = String.length s in
  let comment_len = String.length line_comment in
  let matches_comment i =
    comment_len > 0
    && i + comment_len <= len
    && String.equal (String.sub s ~pos:i ~len:comment_len) line_comment
  in
  let rec loop i =
    if i >= len
    then ()
    else if matches_comment i
    then (
      let j = scan_to_eol s ~pos:i in
      add_span buf "tok-com" (String.sub s ~pos:i ~len:(j - i));
      loop j)
    else if Char.equal s.[i] '"' || (allow_single_quote && Char.equal s.[i] '\'')
    then (
      let j = scan_quoted s ~pos:i ~quote:s.[i] in
      add_span buf "tok-str" (String.sub s ~pos:i ~len:(j - i));
      loop j)
    else if Char.is_digit s.[i]
    then (
      let j = scan_number s ~pos:i in
      add_span buf "tok-num" (String.sub s ~pos:i ~len:(j - i));
      loop j)
    else if is_ident_start s.[i]
    then (
      let j = scan_ident s ~pos:i in
      let word = String.sub s ~pos:i ~len:(j - i) in
      if Set.mem keywords word then add_span buf "tok-kw" word else escape_into buf word;
      loop j)
    else (
      escape_into buf (String.of_char s.[i]);
      loop (i + 1))
  in
  loop 0
;;

let highlight_yaml buf s =
  let lines = String.split s ~on:'\n' in
  let last_idx = List.length lines - 1 in
  List.iteri lines ~f:(fun idx line ->
    let trimmed = String.lstrip line in
    if String.is_prefix trimmed ~prefix:"#"
    then add_span buf "tok-com" line
    else (
      match String.index line ':' with
      | Some colon_idx when colon_idx > 0 ->
        let before = String.prefix line colon_idx in
        let after = String.drop_prefix line colon_idx in
        if String.for_all before ~f:(fun c -> not (Char.equal c '"'))
        then (
          add_span buf "tok-key" before;
          escape_into buf ":";
          let value_part = String.drop_prefix after 1 in
          highlight_generic
            ~keywords:(String.Set.of_list [ "true"; "false"; "null" ])
            ~line_comment:"#"
            ~allow_single_quote:true
            buf
            value_part)
        else escape_into buf line
      | _ -> escape_into buf line);
    if idx < last_idx then Buffer.add_char buf '\n')
;;

let scan_gcode_number s ~pos =
  let len = String.length s in
  let rec loop i seen_dot =
    if i >= len
    then len
    else (
      match s.[i] with
      | '0' .. '9' -> loop (i + 1) seen_dot
      | '.' when not seen_dot -> loop (i + 1) true
      | _ -> i)
  in
  loop pos false
;;

let highlight_gcode buf s =
  let lines = String.split s ~on:'\n' in
  let last_idx = List.length lines - 1 in
  List.iteri lines ~f:(fun idx line ->
    let code_part, comment_part =
      match String.index line ';' with
      | Some c_idx -> String.prefix line c_idx, Some (String.drop_prefix line c_idx)
      | None -> line, None
    in
    let len = String.length code_part in
    let rec loop i =
      if i >= len
      then ()
      else (
        match code_part.[i] with
        | ('G' | 'M' | 'T') when i + 1 < len && Char.is_digit code_part.[i + 1] ->
          let j = scan_gcode_number code_part ~pos:(i + 1) in
          add_span buf "tok-kw" (String.sub code_part ~pos:i ~len:(j - i));
          loop j
        | ('X' | 'Y' | 'Z' | 'E' | 'F' | 'S' | 'P' | 'I' | 'J' | 'K' | 'R')
          when i + 1 < len
               && (Char.is_digit code_part.[i + 1]
                   || (Char.equal code_part.[i + 1] '-'
                       && i + 2 < len
                       && Char.is_digit code_part.[i + 2])) ->
          let start_num = if Char.equal code_part.[i + 1] '-' then i + 2 else i + 1 in
          let j = scan_gcode_number code_part ~pos:start_num in
          add_span buf "tok-type" (String.of_char code_part.[i]);
          add_span buf "tok-num" (String.sub code_part ~pos:(i + 1) ~len:(j - i - 1));
          loop j
        | c ->
          escape_into buf (String.of_char c);
          loop (i + 1))
    in
    loop 0;
    Option.iter comment_part ~f:(add_span buf "tok-com");
    if idx < last_idx then Buffer.add_char buf '\n')
;;

let highlight_diff buf s =
  let lines = String.split s ~on:'\n' in
  let last_idx = List.length lines - 1 in
  List.iteri lines ~f:(fun idx line ->
    if String.is_prefix line ~prefix:"@@"
    then add_span buf "tok-type" line
    else if String.is_prefix line ~prefix:"+" && not (String.is_prefix line ~prefix:"+++")
    then add_span buf "tok-add" line
    else if String.is_prefix line ~prefix:"-" && not (String.is_prefix line ~prefix:"---")
    then add_span buf "tok-del" line
    else escape_into buf line;
    if idx < last_idx then Buffer.add_char buf '\n')
;;

let next_non_ws_is_colon s ~pos =
  let len = String.length s in
  let rec loop i =
    if i >= len
    then false
    else (
      match s.[i] with
      | ' ' | '\t' | '\n' | '\r' -> loop (i + 1)
      | ':' -> true
      | _ -> false)
  in
  loop pos
;;

let highlight_json buf s =
  let len = String.length s in
  let rec loop i =
    if i >= len
    then ()
    else if Char.equal s.[i] '"'
    then (
      let j = scan_quoted s ~pos:i ~quote:'"' in
      let token = String.sub s ~pos:i ~len:(j - i) in
      if next_non_ws_is_colon s ~pos:j
      then add_span buf "tok-key" token
      else add_span buf "tok-str" token;
      loop j)
    else if
      Char.is_digit s.[i]
      || (Char.equal s.[i] '-' && i + 1 < len && Char.is_digit s.[i + 1])
    then (
      let start_n = if Char.equal s.[i] '-' then i + 1 else i in
      let j = scan_number s ~pos:start_n in
      add_span buf "tok-num" (String.sub s ~pos:i ~len:(j - i));
      loop j)
    else if is_ident_start s.[i]
    then (
      let j = scan_ident s ~pos:i in
      let word = String.sub s ~pos:i ~len:(j - i) in
      if List.mem [ "true"; "false"; "null" ] word ~equal:String.equal
      then add_span buf "tok-kw" word
      else escape_into buf word;
      loop j)
    else (
      escape_into buf (String.of_char s.[i]);
      loop (i + 1))
  in
  loop 0
;;

let normalize_lang raw =
  let cleaned = String.strip raw |> String.lowercase in
  if String.is_empty cleaned
  then None
  else if
    String.for_all cleaned ~f:(fun c ->
      Char.is_alphanum c || Char.equal c '-' || Char.equal c '_' || Char.equal c '+')
  then Some cleaned
  else None
;;

let render_code_block ~language ~code =
  let norm_lang = Option.bind language ~f:normalize_lang in
  let buf = Buffer.create (String.length code + 64) in
  Buffer.add_string buf "<pre class=\"code-block\"";
  Option.iter norm_lang ~f:(fun lang ->
    Buffer.add_string buf " data-lang=\"";
    escape_into buf lang;
    Buffer.add_char buf '"');
  Buffer.add_string buf "><code";
  Option.iter norm_lang ~f:(fun lang ->
    Buffer.add_string buf " class=\"language-";
    escape_into buf lang;
    Buffer.add_char buf '"');
  Buffer.add_char buf '>';
  (match norm_lang with
   | Some ("ocaml" | "ml" | "mli") -> highlight_ocaml buf code
   | Some ("bash" | "sh" | "shell" | "zsh") ->
     highlight_generic
       ~keywords:bash_keywords
       ~line_comment:"#"
       ~allow_single_quote:true
       buf
       code
   | Some ("python" | "py") ->
     highlight_generic
       ~keywords:python_keywords
       ~line_comment:"#"
       ~allow_single_quote:true
       buf
       code
   | Some ("typescript" | "ts" | "javascript" | "js") ->
     highlight_generic
       ~keywords:js_keywords
       ~line_comment:"//"
       ~allow_single_quote:true
       buf
       code
   | Some ("yaml" | "yml") -> highlight_yaml buf code
   | Some "json" -> highlight_json buf code
   | Some ("gcode" | "g-code") -> highlight_gcode buf code
   | Some ("diff" | "patch") -> highlight_diff buf code
   | _ -> escape_into buf code);
  Buffer.add_string buf "</code></pre>\n";
  Buffer.contents buf
;;
