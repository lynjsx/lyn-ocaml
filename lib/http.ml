(** HTTP/1.1: requests as they come in, answers as they go out. What two servers could read differently is refused. *)

let find hay needle from =
  let n = String.length hay and m = String.length needle in
  if m = 0 then Some from
  else
    let rec go i =
      if i + m > n then None
      else
        match String.index_from_opt hay i needle.[0] with
        | None -> None
        | Some i when i + m > n -> None
        | Some i ->
            let rec same k = k = m || (String.unsafe_get hay (i + k) = String.unsafe_get needle k && same (k + 1)) in
            if same 1 then Some i else go (i + 1)
    in
    go from

let breaks s = String.exists (fun c -> c = '\r' || c = '\n' || c = '\000') s

let url_decode ?(plus = true) s =
  let n = String.length s in
  let b = Buffer.create n in
  let hex c = match c with '0' .. '9' -> Char.code c - 48 | 'a' .. 'f' -> Char.code c - 87 | 'A' .. 'F' -> Char.code c - 55 | _ -> -1 in
  let rec go i =
    if i < n then
      match s.[i] with
      | '+' when plus -> Buffer.add_char b ' '; go (i + 1)
      | '%' when i + 2 < n && hex s.[i + 1] >= 0 && hex s.[i + 2] >= 0 -> Buffer.add_char b (Char.chr ((hex s.[i + 1] * 16) + hex s.[i + 2])); go (i + 3)
      | c -> Buffer.add_char b c; go (i + 1)
  in
  go 0;
  Buffer.contents b

let url_encode s =
  let b = Buffer.create (String.length s) in
  String.iter (fun c -> match c with 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '-' | '_' | '.' | '~' -> Buffer.add_char b c | c -> Printf.bprintf b "%%%02X" (Char.code c)) s;
  Buffer.contents b

let max_fields = 1000

(** The fields of a=1&b=2, the first [max_fields] of them. What comes after isn't looked at: 10 MB of & would be ten
    million pieces *)
let parse_query q =
  let n = String.length q in
  let rec go from count acc =
    if from > n || count = max_fields then List.rev acc
    else
      let e = Option.value ~default:n (String.index_from_opt q from '&') in
      let p = String.sub q from (e - from) in
      let field () = match String.index_opt p '=' with Some i -> (url_decode (String.sub p 0 i), url_decode (String.sub p (i + 1) (String.length p - i - 1))) | None -> (url_decode p, "") in
      go (e + 1) (count + 1) (if p = "" then acc else field () :: acc)
  in
  go 0 0 []

(** A file someone sent: its name is only letters, digits and - _ . and what it is was read from its first bytes *)
type upload = { name : string; kind : string; bytes : string }

let safe_name raw =
  let base = match String.rindex_opt (String.map (fun c -> if c = '\\' then '/' else c) raw) '/' with Some i -> String.sub raw (i + 1) (String.length raw - i - 1) | None -> raw in
  let s = String.map (fun c -> match c with 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '-' | '_' | '.' -> c | _ -> '_') base in
  (* the dots it begins with, all at once: a visitor can send a million *)
  let strip s = let n = String.length s in let rec dots i = if i < n && s.[i] = '.' then dots (i + 1) else i in let i = dots 0 in String.sub s i (n - i) in
  let s = strip s in
  let n = String.length s in
  let s = if n > 120 then strip (String.sub s (n - 120) 120) else s in
  if s = "" then "file" else s

let sniff name bytes =
  let has p = String.starts_with ~prefix:p bytes in
  if has "\x89PNG\r\n\x1a\n" then "image/png"
  else if has "\xff\xd8\xff" then "image/jpeg"
  else if has "GIF87a" || has "GIF89a" then "image/gif"
  else if has "RIFF" && String.length bytes >= 12 && String.sub bytes 8 4 = "WEBP" then "image/webp"
  else if has "%PDF" then "application/pdf"
  else if has "PK\x03\x04" then "application/zip"
  else match String.lowercase_ascii (Filename.extension name) with ".txt" | ".log" | ".md" -> "text/plain; charset=utf-8" | ".csv" -> "text/csv; charset=utf-8" | ".json" -> "application/json" | _ -> "application/octet-stream"

let multipart boundary body : (string * string) list * (string * upload) list =
  let delim = "--" ^ boundary in
  let fields = ref [] and files = ref [] in
  let param key head =
    (* name=" also ends filename=" *)
    let rec go from =
      match find head (key ^ "=\"") from with
      | Some i when i > 0 && head.[i - 1] <> ' ' && head.[i - 1] <> ';' -> go (i + 1)
      | Some i -> let s = i + String.length key + 2 in Option.map (fun e -> String.sub head s (e - s)) (String.index_from_opt head s '"')
      | None -> None
    in
    go 0
  in
  let rec part pos count =
    if count < 100 then
      match find body delim pos with
      | None -> ()
      | Some i -> (
          let s = i + String.length delim in
          if s + 2 > String.length body || String.sub body s 2 = "--" then ()
          else
            match find body "\r\n\r\n" s with
            | None -> ()
            | Some h ->
                let head = String.sub body s (h - s) in
                let from = h + 4 in
                (match find body ("\r\n" ^ delim) from with
                | None -> ()
                | Some e ->
                    let data = String.sub body from (e - from) in
                    (match (param "name" head, param "filename" head) with
                    | Some n, Some f when f <> "" || data <> "" -> let name = safe_name f in files := (n, { name; kind = sniff name data; bytes = data }) :: !files
                    | Some _, Some _ -> ()
                    | Some n, None -> fields := (n, data) :: !fields
                    | None, _ -> ());
                    part (e + 2) (count + 1)))
  in
  part 0 0;
  (List.rev !fields, List.rev !files)

module Request = struct
  type t = {
    meth : string;
    target : string;
    path : string;                        (* as it was sent, without the query *)
    query : (string * string) list;
    headers : (string * string) list;     (* names in lower case *)
    body : string;
    peer : string;                        (* the address the connection comes from *)
    params : (string * string) list;      (* of the address: /items/:id *)
  }

  let header r n = List.assoc_opt n r.headers

  let make ?(headers = []) ?(body = "") ?(peer = "127.0.0.1") meth target =
    let path, q = match String.index_opt target '?' with Some i -> (String.sub target 0 i, String.sub target (i + 1) (String.length target - i - 1)) | None -> (target, "") in
    { meth; target; path; query = parse_query q; headers = List.map (fun (k, v) -> (String.lowercase_ascii k, v)) headers; body; peer; params = [] }

  let cookie r n =
    match header r "cookie" with
    | None -> None
    | Some c ->
        List.find_map
          (fun p -> match String.index_opt p '=' with Some i when String.trim (String.sub p 0 i) = n -> Some (String.trim (String.sub p (i + 1) (String.length p - i - 1))) | _ -> None)
          (String.split_on_char ';' c)

  (** The proxies in front, by address: only what they say about the visitor is believed *)
  let proxies () = List.filter (( <> ) "") (List.map String.trim (String.split_on_char ',' (Config.string "TRUSTED_PROXIES")))
  let behind_proxy r = List.mem r.peer (proxies ())

  (** The visitor's address: the last one a trusted proxy added *)
  let ip r =
    if not (behind_proxy r) then r.peer
    else
      (* every X-Forwarded-For line, in the order they came: a proxy may add its own after the visitor's *)
      match List.filter_map (fun (k, v) -> if k = "x-forwarded-for" then Some v else None) r.headers with
      | [] -> r.peer
      | lines ->
          let l = String.concat "," lines in
          let l = List.rev_map String.trim (String.split_on_char ',' l) in
          let proxies = proxies () in
          (match List.find_opt (fun a -> a <> "" && not (List.mem a proxies)) l with Some a when String.length a <= 45 -> a | _ -> r.peer)

  let https r = behind_proxy r && header r "x-forwarded-proto" = Some "https"

  let form r =
    match header r "content-type" with
    | Some t when String.starts_with ~prefix:"application/x-www-form-urlencoded" t -> (parse_query r.body, [])
    | Some t when String.starts_with ~prefix:"multipart/form-data" t -> (
        match find t "boundary=" 0 with
        | Some i ->
            let b = String.sub t (i + 9) (String.length t - i - 9) in
            let b = match String.index_opt b ';' with Some i -> String.sub b 0 i | None -> b in
            let b = String.trim b in
            let n = String.length b in
            let b = if n >= 2 && b.[0] = '"' then String.sub b 1 (n - 2) else b in
            if b = "" || String.length b > 70 then ([], []) else multipart b r.body
        | None -> ([], []))
    | _ -> ([], [])
end

module Response = struct
  type t = { status : int; headers : (string * string) list; body : string }

  let reason = function
    | 200 -> "OK" | 201 -> "Created" | 204 -> "No Content" | 206 -> "Partial Content" | 301 -> "Moved Permanently" | 302 -> "Found" | 303 -> "See Other" | 304 -> "Not Modified"
    | 307 -> "Temporary Redirect" | 308 -> "Permanent Redirect" | 400 -> "Bad Request" | 401 -> "Unauthorized" | 403 -> "Forbidden" | 404 -> "Not Found" | 405 -> "Method Not Allowed"
    | 408 -> "Request Timeout" | 411 -> "Length Required" | 413 -> "Content Too Large" | 414 -> "URI Too Long" | 415 -> "Unsupported Media Type" | 422 -> "Unprocessable Content"
    | 429 -> "Too Many Requests" | 431 -> "Request Header Fields Too Large" | 500 -> "Internal Server Error" | 501 -> "Not Implemented" | 503 -> "Service Unavailable" | 505 -> "HTTP Version Not Supported"
    | _ -> "Status"

  let is_token s = s <> "" && String.for_all (fun c -> match c with 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '-' | '_' -> true | _ -> false) s

  (** An address goes out in ASCII: what isn't is percent-encoded, byte by byte. Any other value stays as it is, UTF-8 too. *)
  let sent k v =
    if String.lowercase_ascii k <> "location" || String.for_all (fun c -> c < '\128') v then v
    else String.concat "" (List.map (fun c -> if c < '\128' then String.make 1 c else Printf.sprintf "%%%02X" (Char.code c)) (List.of_seq (String.to_seq v)))

  let with_header k v r =
    if not (is_token k) || breaks v then invalid_arg ("not a header: " ^ String.escaped k);
    let low = String.lowercase_ascii k in
    { r with headers = List.filter (fun (n, _) -> String.lowercase_ascii n <> low) r.headers @ [ (k, sent k v) ] }

  let add_header k v r =
    if not (is_token k) || breaks v then invalid_arg ("not a header: " ^ String.escaped k);
    { r with headers = r.headers @ [ (k, sent k v) ] }

  let header r n = let n = String.lowercase_ascii n in List.find_map (fun (k, v) -> if String.lowercase_ascii k = n then Some v else None) r.headers

  let make ?(status = 200) ?(kind = "text/plain; charset=utf-8") body = with_header "Content-Type" kind { status; headers = []; body }
  let text ?status body = make ?status body
  let html ?status body = make ?status ~kind:"text/html; charset=utf-8" body
  let json ?status j = make ?status ~kind:"application/json; charset=utf-8" (Json.to_string j)
  let empty status = { status; headers = []; body = "" }

  (** A file to save: what it is called is only letters, digits and - _ . *)
  let download ~name ?(kind = "application/octet-stream") body = make ~kind body |> with_header "Content-Disposition" (Printf.sprintf "attachment; filename=\"%s\"" (safe_name name))

  (** To another page of this site *)
  let redirect ?(status = 303) url =
    if not (Html.is_local url) then invalid_arg "Response.redirect stays on this site: use Response.redirect_away for another one";
    with_header "Location" url (empty status)

  let redirect_away ?(status = 303) url =
    (match Html.scheme url with Some (("http" | "https"), _) when not (breaks url) -> () | _ -> invalid_arg "Response.redirect_away takes an http:// or https:// address");
    with_header "Location" url (empty status)

  (** One cell of a CSV file. A text that a spreadsheet would run as a formula gets a ' in front. *)
  let csv_cell s =
    let number = s <> "" && (float_of_string_opt s <> None) && String.for_all (fun c -> match c with '0' .. '9' | '-' | '+' | '.' | 'e' | 'E' -> true | _ -> false) s in
    let s = if s <> "" && String.contains "=+-@\t\r" s.[0] && not number then "'" ^ s else s in
    if String.exists (fun c -> c = ',' || c = '"' || c = '\n' || c = '\r') s then "\"" ^ String.concat "\"\"" (String.split_on_char '"' s) ^ "\"" else s

  let csv ~name rows = download ~name ~kind:"text/csv; charset=utf-8" (String.concat "" (List.map (fun r -> String.concat "," (List.map csv_cell r) ^ "\r\n") rows))
end

(* ---- files in public/ ---- *)

module Static = struct
  let kind p =
    match String.lowercase_ascii (Filename.extension p) with
    | ".css" -> "text/css; charset=utf-8" | ".js" | ".mjs" -> "text/javascript; charset=utf-8" | ".json" | ".webmanifest" -> "application/json; charset=utf-8" | ".svg" -> "image/svg+xml"
    | ".png" -> "image/png" | ".jpg" | ".jpeg" -> "image/jpeg" | ".gif" -> "image/gif" | ".webp" -> "image/webp" | ".avif" -> "image/avif" | ".ico" -> "image/x-icon" | ".html" -> "text/html; charset=utf-8"
    | ".txt" -> "text/plain; charset=utf-8" | ".xml" -> "application/xml" | ".pdf" -> "application/pdf" | ".woff2" -> "font/woff2" | ".woff" -> "font/woff" | ".mp4" -> "video/mp4" | _ -> "application/octet-stream"

  (** The file an address means in root: never one above it, hidden, or that a link leads out to *)
  let find root path =
    let path = url_decode ~plus:false path in
    if path = "" || path.[0] <> '/' || String.exists (fun c -> c = '\000' || c = '\\') path then None
    else
      let segs = String.split_on_char '/' (String.sub path 1 (String.length path - 1)) in
      if List.exists (fun s -> s = "" || s.[0] = '.') segs then None
      else
        match (Unix.realpath root, Unix.realpath (String.concat "/" (root :: segs))) with
        | exception Unix.Unix_error _ -> None
        | r, f -> if String.starts_with ~prefix:(r ^ "/") f && (Unix.stat f).st_kind = Unix.S_REG then Some f else None

  let serve root (r : Request.t) =
    if r.meth <> "GET" && r.meth <> "HEAD" then None
    else
      match find root r.path with
      | None -> None
      | Some f ->
          let st = Unix.stat f in
          let tag = Printf.sprintf "\"%x-%x\"" (int_of_float (st.st_mtime *. 1000.)) st.st_size in
          let finish x =
            Response.with_header "ETag" tag x |> Response.with_header "Cache-Control" (if Config.production () then "public, max-age=300" else "no-cache")
          in
          if Request.header r "if-none-match" = Some tag then Some (finish (Response.empty 304))
          else if st.st_size > 64 * 1024 * 1024 then Some (Response.text ~status:413 "This file is too large to be served from public/")
          else
            let ic = open_in_bin f in
            let s = Fun.protect ~finally:(fun () -> close_in ic) (fun () -> really_input_string ic (in_channel_length ic)) in
            Some (finish (Response.make ~kind:(kind f) s))
end

(* ---- the connection ---- *)

exception Refused of int * string

type limits = { head : int; body : int; seconds : float; connections : int }

let refuse status fmt = Printf.ksprintf (fun m -> raise (Refused (status, m))) fmt

(** Bytes from a socket, until the whole request took longer than it may *)
type reader = { fd : Unix.file_descr; buf : Buffer.t; chunk : Bytes.t; until : float }

let fill r =
  let left = r.until -. Unix.gettimeofday () in
  if left <= 0. then refuse 408 "The request took too long";
  (match Unix.select [ r.fd ] [] [] left with [], _, _ -> refuse 408 "The request took too long" | _ -> () | exception Unix.Unix_error (EINTR, _, _) -> ());
  match Unix.read r.fd r.chunk 0 (Bytes.length r.chunk) with
  | 0 -> false
  | n -> Buffer.add_subbytes r.buf r.chunk 0 n; true
  | exception Unix.Unix_error (EINTR, _, _) -> true

let tchar c = match c with 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '!' | '#' | '$' | '%' | '&' | '\'' | '*' | '+' | '-' | '.' | '^' | '_' | '`' | '|' | '~' -> true | _ -> false
let digits s = s <> "" && String.length s <= 15 && String.for_all (fun c -> c >= '0' && c <= '9') s

(** One request, or None when the other side has gone. Raises Refused. *)
let read limits ~peer r : (Request.t * bool) option =
  let rec head from =
    let s = Buffer.contents r.buf in
    match find s "\r\n\r\n" (max 0 (from - 3)) with
    | Some i when i <= limits.head -> Some (s, i)
    | _ when String.length s > limits.head -> refuse 431 "The request's head is too large"
    | _ ->
        let n = String.length s in
        if fill r then head n else if n = 0 then None else refuse 400 "The request stops half-way"
  in
  match head 0 with
  | None -> None
  | Some (s, i) ->
      let lines =
        let rec go from acc = match find s "\r\n" from with Some j when j < i -> go (j + 2) (String.sub s from (j - from) :: acc) | _ -> List.rev (String.sub s from (i - from) :: acc) in
        go 0 []
      in
      let first, rest = match lines with f :: r -> (f, r) | [] -> refuse 400 "No request" in
      let meth, target, version = match String.split_on_char ' ' first with [ m; t; v ] -> (m, t, v) | _ -> refuse 400 "Not an HTTP request" in
      if version <> "HTTP/1.1" && version <> "HTTP/1.0" then refuse 505 "HTTP/1.1 is spoken here";
      if meth = "" || String.length meth > 16 || not (String.for_all tchar meth) then refuse 400 "Not a method";
      if String.length target > 8192 then refuse 414 "The address is too long";
      if target = "" || target.[0] <> '/' || String.exists (fun c -> Char.code c <= 32 || Char.code c >= 127) target then refuse 400 "Not an address";
      let headers =
        List.map
          (fun l ->
            match String.index_opt l ':' with
            | Some c when c > 0 && String.for_all tchar (String.sub l 0 c) ->
                let v = String.trim (String.sub l (c + 1) (String.length l - c - 1)) in
                if String.exists (fun c -> Char.code c < 32 && c <> '\t' || c = '\127') v then refuse 400 "Not a header";
                (String.lowercase_ascii (String.sub l 0 c), v)
            | _ -> refuse 400 "Not a header")
          rest
      in
      if List.length headers > 100 then refuse 431 "Too many headers";
      let only n = match List.filter (fun (k, _) -> k = n) headers with [] -> None | [ (_, v) ] -> Some v | _ -> refuse 400 "%s is there twice" n in
      (match only "host" with None when version = "HTTP/1.1" -> refuse 400 "No Host" | _ -> ());
      let after = i + 4 in
      (match only "expect" with
       | Some e when String.lowercase_ascii e = "100-continue" -> ignore (Unix.write_substring r.fd "HTTP/1.1 100 Continue\r\n\r\n" 0 25)
       | Some _ -> refuse 400 "Not an expectation known here"
       | None -> ());
      let body, stop =
        match (only "transfer-encoding", only "content-length") with
        | Some _, Some _ -> refuse 400 "Two lengths"
        | Some te, None ->
            if String.lowercase_ascii te <> "chunked" then refuse 501 "Only chunked is understood";
            let out = Buffer.create 4096 in
            let rec line from =
              (* only where the line can be: a copy of all of it for each chunk would take minutes for a million of them *)
              let s = Buffer.sub r.buf from (min 66 (Buffer.length r.buf - from)) in
              match find s "\r\n" 0 with
              | Some j -> (String.sub s 0 j, from + j + 2)
              | None -> if String.length s > 65 then refuse 400 "Not a chunk" else if fill r then line from else refuse 400 "The request stops half-way"
            in
            let rec need n = if Buffer.length r.buf < n then if fill r then need n else refuse 400 "The request stops half-way" in
            let rec go pos =
              let size, from = line pos in
              if size = "" || String.length size > 8 || not (String.for_all (fun c -> match c with '0' .. '9' | 'a' .. 'f' | 'A' .. 'F' -> true | _ -> false) size) then refuse 400 "Not a chunk";
              let n = int_of_string ("0x" ^ size) in
              if Buffer.length out + n > limits.body then refuse 413 "The request is too large";
              need (from + n + 2);
              if Buffer.sub r.buf (from + n) 2 <> "\r\n" then refuse 400 "Not a chunk";
              if n = 0 then from + 2 else (Buffer.add_string out (Buffer.sub r.buf from n); go (from + n + 2))
            in
            let stop = go after in
            (Buffer.contents out, stop)
        | None, Some l ->
            if not (digits l) then refuse 400 "Not a length";
            let n = int_of_string l in
            if n > limits.body then refuse 413 "The request is too large";
            let rec need () = if Buffer.length r.buf < after + n then if fill r then need () else refuse 400 "The request stops half-way" in
            need ();
            (Buffer.sub r.buf after n, after + n)
        | None, None -> ("", after)
      in
      (* what comes after it belongs to the next request *)
      let left = Buffer.sub r.buf stop (Buffer.length r.buf - stop) in
      Buffer.clear r.buf;
      Buffer.add_string r.buf left;
      let keep =
        version = "HTTP/1.1" && match List.assoc_opt "connection" headers with Some c -> not (List.exists (fun s -> String.lowercase_ascii (String.trim s) = "close") (String.split_on_char ',' c)) | None -> true
      in
      Some (Request.make ~headers ~body ~peer meth target, keep)

let write_all fd s =
  let n = String.length s in
  let rec go i = if i < n then go (i + Unix.write_substring fd s i (min 65536 (n - i))) in
  go 0

let send fd ~keep ~head (r : Response.t) =
  let b = Buffer.create (String.length r.body + 512) in
  Printf.bprintf b "HTTP/1.1 %d %s\r\n" r.status (Response.reason r.status);
  List.iter (fun (k, v) -> Printf.bprintf b "%s: %s\r\n" k v) r.headers;
  if r.status <> 204 && r.status <> 304 then Printf.bprintf b "Content-Length: %d\r\n" (String.length r.body);
  Printf.bprintf b "Connection: %s\r\n\r\n" (if keep then "keep-alive" else "close");
  if not head && r.status <> 204 && r.status <> 304 then Buffer.add_string b r.body;
  write_all fd (Buffer.contents b)

(** Lets an answer arrive before the rest of the request makes the system drop the connection, for a second at most *)
let hang_up fd =
  let chunk = Bytes.create 16384 in
  try
    Unix.shutdown fd SHUTDOWN_SEND;
    let t = Unix.gettimeofday () +. 1. in
    while Unix.gettimeofday () < t && (match Unix.select [ fd ] [] [] 0.3 with [], _, _ -> false | _ -> Unix.read fd chunk 0 16384 > 0) do () done
  with Unix.Unix_error _ -> ()

(** Answers connections, each in its thread, at most limits.connections at once *)
let serve ?until socket limits (handle : Request.t -> Response.t) =
  let lock = Mutex.create () and open_ = ref 0 in
  let count d = Mutex.lock lock; open_ := !open_ + d; let n = !open_ in Mutex.unlock lock; n in
  let connection (fd, addr) =
    let peer = match addr with Unix.ADDR_INET (a, _) -> (let s = Unix.string_of_inet_addr a in if String.starts_with ~prefix:"::ffff:" s then String.sub s 7 (String.length s - 7) else s) | ADDR_UNIX _ -> "local" in
    (try
       Unix.setsockopt_float fd SO_SNDTIMEO 20.;
       (try Unix.setsockopt fd TCP_NODELAY true with Unix.Unix_error _ -> ());
       let buf = Buffer.create 4096 and chunk = Bytes.create 16384 in
       let rec go n =
         (* an idle connection waits for its next request for five seconds *)
         let ready = Buffer.length buf > 0 || (match Unix.select [ fd ] [] [] (if n = 0 then limits.seconds else 5.) with [], _, _ -> false | _ -> true) in
         if ready then
           match read limits ~peer { fd; buf; chunk; until = Unix.gettimeofday () +. limits.seconds } with
           | None -> ()
           | Some (req, keep) ->
               (* a server that stops has no connection left that it would go on answering *)
               let keep = keep && until = None && n < 100 && !open_ < limits.connections * 3 / 4 in
               let resp = try handle req with e -> Log.error "%s %s: %s" req.meth req.path (Printexc.to_string e); Response.text ~status:500 "Something went wrong" in
               send fd ~keep ~head:(req.meth = "HEAD") resp;
               if keep then go (n + 1)
           | exception Refused (status, m) ->
               send fd ~keep:false ~head:false (Response.text ~status m);
               hang_up fd
       in
       go 0
     with Unix.Unix_error _ | Sys_error _ -> ());
    (try Unix.close fd with Unix.Unix_error _ -> ());
    ignore (count (-1))
  in
  (* one too many: it is told so, by one of a few threads that no connection above the limit waits for *)
  let leaving = ref 0 in
  let turn_away gently fd =
    (try
       Unix.setsockopt_float fd SO_SNDTIMEO 1.;
       send fd ~keep:false ~head:false (Response.text ~status:503 "Too many visitors at once: try again in a moment" |> Response.with_header "Retry-After" "2");
       if gently then hang_up fd
     with Unix.Unix_error _ | Sys_error _ -> ());
    (try Unix.close fd with Unix.Unix_error _ -> ());
    if gently then Ctx.locked lock (fun () -> decr leaving)
  in
  let stoppable = Option.value ~default:(ref false) until in
  (* a server that may stop looks up from time to time *)
  let wait () = match Unix.select [ socket ] [] [] 0.1 with [], _, _ -> false | _ -> true | exception Unix.Unix_error (EINTR, _, _) -> false in
  while not !stoppable do
    if wait () then
    match Unix.accept ~cloexec:true socket with
    | (fd, _) as c ->
        if count 1 > limits.connections then (
          ignore (count (-1));
          let gently = Ctx.locked lock (fun () -> !leaving < 32 && (incr leaving; true)) in
          if not gently then turn_away false fd
          else try ignore (Thread.create (turn_away true) fd) with _ -> Ctx.locked lock (fun () -> decr leaving); turn_away false fd)
        else ( try ignore (Thread.create connection c) with _ -> (try Unix.close fd with Unix.Unix_error _ -> ()); ignore (count (-1)))
    | exception Unix.Unix_error ((EINTR | ECONNABORTED), _, _) -> ()
    | exception Unix.Unix_error ((EMFILE | ENFILE), _, _) -> Log.warn "too many open files"; Thread.delay 0.05
  done
