(** Text in HTML, and addresses that can't run anything: as the browser runtime does it *)

let escape s =
  let b = Buffer.create (String.length s + 16) in
  String.iter (function '&' -> Buffer.add_string b "&amp;" | '<' -> Buffer.add_string b "&lt;" | '>' -> Buffer.add_string b "&gt;" | '"' -> Buffer.add_string b "&quot;" | '\'' -> Buffer.add_string b "&#39;" | '\000' -> () | c -> Buffer.add_char b c) s;
  Buffer.contents b

let is_void_tag t = List.mem (String.lowercase_ascii t) [ "area"; "base"; "br"; "col"; "embed"; "hr"; "img"; "input"; "link"; "meta"; "source"; "track"; "wbr" ]
let is_url_attr a = List.mem a [ "href"; "xlink:href"; "src"; "action"; "formaction"; "poster"; "cite"; "srcset"; "data" ]

(** The scheme a browser would see: it leaves out what stands before it, and tabs and line breaks in it *)
let scheme url =
  let b = Buffer.create 16 in
  let started = ref false in
  String.iter
    (fun c ->
      if (not !started) && Char.code c <= 32 then ()
      else (
        started := true;
        if c <> '\t' && c <> '\n' && c <> '\r' then Buffer.add_char b (Char.lowercase_ascii c)))
    url;
  let s = Buffer.contents b in
  match String.index_opt s ':' with
  | Some i when i > 0 && s.[0] >= 'a' && s.[0] <= 'z' && String.for_all (fun c -> (c >= 'a' && c <= 'z') || (c >= '0' && c <= '9') || c = '+' || c = '.' || c = '-') (String.sub s 0 i) -> Some (String.sub s 0 i, s)
  | _ -> None

let rec safe_url attr url =
  if attr = "srcset" then
    let ok c =
      let c = String.trim c in
      let u = match String.index_opt c ' ' with Some i -> String.sub c 0 i | None -> c in
      safe_url "src" u = u
    in
    if List.for_all ok (String.split_on_char ',' url) then url else "about:blank"
  else
    match scheme url with
    | None -> url
    | Some (("http" | "https" | "mailto" | "tel" | "sms" | "blob"), _) -> url
    | Some ("data", s) when (attr = "src" || attr = "poster") && String.starts_with ~prefix:"data:image/" s -> url
    | _ -> "about:blank"

(** An address on this site: for redirects *)
let is_local url =
  url <> "" && url.[0] = '/' && (String.length url = 1 || (url.[1] <> '/' && url.[1] <> '\\')) && String.for_all (fun c -> Char.code c > 32 && c <> '\\' && c <> '\127') url
