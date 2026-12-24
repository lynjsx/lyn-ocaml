(** Whether a request comes from this computer, for what only the developer may use: Studio, hot reloading, the
    Admin Console when nothing else decides who gets in, and its quick sign-in.

    A connection from 127.0.0.1 isn't enough: a tunnel (ngrok, cloudflared) or a proxy runs on this computer too, and
    connects from there for visitors anywhere. Most say in a header for whom, so every address in such a header has to
    be this computer's as well. Headers never make a visitor more local than one who sends none, and TRUSTED_PROXIES
    has no say in who that is: what counts is the address that connected, [peer].

    What passes nothing on can't be told from a browser here: raw TCP ([ssh -R], [ngrok tcp]), and a proxy that isn't
    set to send X-Forwarded-For, such as nginx with only [proxy_pass]. *)

(** Whether an address is this computer's: 127.0.0.0/8 or ::1, also written ::ffff:127.0.0.1. Only a whole address is
    one, not 127.1, 0177.0.0.1, 127.example.com or ::1%lo0. *)
let is_loopback a =
  if String.contains a ':' then
    String.for_all (fun c -> match c with '0' .. '9' | 'a' .. 'f' | 'A' .. 'F' | ':' | '.' -> true | _ -> false) a
    && match Unix.string_of_inet_addr (Unix.inet_addr_of_string a) with
       | s -> s = "::1" || String.starts_with ~prefix:"::ffff:127." s
       | exception Failure _ -> false
  else
    let byte p = match int_of_string_opt p with Some n -> n >= 0 && n < 256 && string_of_int n = p | None -> false in
    match String.split_on_char '.' a with [ "127"; b; c; d ] -> List.for_all byte [ b; c; d ] | _ -> false

(** The address or name in "[::1]:80", 127.0.0.1:80 or localhost:80. What is anything more stays as it is, and is
    nobody's: a quote that the visitor left open can swallow what the proxy wrote after it. *)
let bare s =
  let part i n = String.sub s i n and n = String.length s in
  let port i = i = n || (s.[i] = ':' && i + 1 < n && String.for_all (fun c -> c >= '0' && c <= '9') (part (i + 1) (n - i - 1))) in
  match (String.index_opt s '[', String.index_opt s ']', String.index_opt s ':') with
  | Some 0, Some e, _ when port (e + 1) -> part 1 (e - 1)
  | _, _, Some c when port c -> part 0 c
  | _ -> s

(** The parts of a list, each without the quotes around it; an empty one says nothing *)
let parts v =
  List.filter_map
    (fun p ->
      let p = String.trim p in
      let n = String.length p in
      let p = if n > 1 && p.[0] = '"' && p.[n - 1] = '"' then String.trim (String.sub p 1 (n - 2)) else p in
      if p = "" then None else Some p)
    (String.split_on_char ',' v)

(** A Forwarded header (RFC 7239) as names and values, or None when it isn't one from end to end: a visitor sends the
    first part and the proxy adds the rest, so text after a value, a quote left open or a for= after a space could hide
    what the proxy wrote *)
let forwarded v =
  let n = String.length v in
  let rec skip f i = if i < n && f v.[i] then skip f (i + 1) else i in
  let blank c = c = ' ' || c = '\t' and separator c = c = ';' || c = ',' in
  let token c = c > ' ' && c < '\127' && not (String.contains {|"\(),/:;<=>?@[]{}|} c) in
  let plain c = c > ' ' && c < '\127' && not (separator c || c = '"' || c = '\\') in
  let rec pairs acc i =
    let i = skip (fun c -> blank c || separator c) i in
    if i = n then Some (List.rev acc)
    else
      let e = skip token i in
      let eq = skip blank e in
      if e = i || eq = n || v.[eq] <> '=' then None
      else
        let from = skip blank (eq + 1) in
        let value, after =
          if from < n && v.[from] = '"' then match String.index_from_opt v (from + 1) '"' with Some q -> (String.sub v (from + 1) (q - from - 1), q + 1) | None -> ("", from)
          else let e = skip plain from in (String.sub v from (e - from), e)
        in
        let next = skip blank after in
        if after = from || (next < n && not (separator v.[next])) then None
        else pairs ((String.lowercase_ascii (String.sub v i (e - i)), String.trim value) :: acc) next
  in
  pairs [] 0

(** The name in a Host header, in small letters, without its port or an IPv6 address's brackets. None when all of it isn't
    a name, maybe with a port: localhost:80@evil.test, [::1].evil.test and [localhost] name nothing. *)
let host_name h =
  let h = String.lowercase_ascii (String.trim h) in
  let n = bare h in
  let letter c = match c with 'a' .. 'z' | '0' .. '9' | '-' | '_' | '.' -> true | c -> c >= '\128' in
  let address = String.contains n ':' && String.for_all (fun c -> match c with '0' .. '9' | 'a' .. 'f' | ':' | '.' -> true | _ -> false) n
    && match Unix.inet_addr_of_string n with _ -> true | exception Failure _ -> false in
  if address || (n <> "" && n.[0] <> '.' && h.[0] <> '[' && String.for_all letter n) then Some n else None

(** Whether a Host header names this computer: localhost, *.localhost, 127.0.0.1 or [::1], with any port *)
let is_local_host h = match host_name h with Some n -> n = "localhost" || String.ends_with ~suffix:".localhost" n || is_loopback n | None -> false

(** Some why, when the request isn't from this computer or nothing says that it is *)
let elsewhere (r : Http.Request.t) =
  (* X_Forwarded_For and X.Forwarded.For are X-Forwarded-For to many servers *)
  let headers = List.map (fun (k, v) -> (String.map (fun c -> match c with 'a' .. 'z' | '0' .. '9' -> c | _ -> '-') k, v)) r.headers in
  (* X-Real-IP, CF-Connecting-IP, True-Client-IP, X-Client-IP, X-Cluster-Client-IP, Fly-Client-IP, X-Original-Forwarded-For... *)
  let names_address k = List.exists (fun suffix -> String.ends_with ~suffix k) [ "forwarded-for"; "real-ip"; "connecting-ip"; "client-ip" ] in
  let said name v = List.filter_map (fun (n, v) -> if n = name then Some v else None) (Option.value ~default:[ ("for", "") ] (forwarded v)) in
  let addresses (k, v) = if k = "forwarded" then said "for" v else if names_address k then parts v else [] in
  let host = Option.bind (Http.Request.header r "host") host_name in
  (* a tunnel that asks for localhost says here which name the visitor used *)
  let other_name n = not (is_local_host n || (host <> None && host_name n = host)) in
  let names (k, v) = if k = "forwarded" then said "host" v else if k = "x-forwarded-host" then parts v else [] in
  let remote h = List.exists (fun a -> not (is_loopback (bare a))) (addresses h) || List.exists other_name (names h) in
  let passed_on (k, _) = k = "via" || k = "forwarded" || String.starts_with ~prefix:"x-forwarded-" k || names_address k in
  let shown v = String.map (fun c -> if c >= ' ' && c <= '~' then c else '?') (if String.length v > 100 then String.sub v 0 100 else v) in
  if not (is_loopback r.peer) then Some "it comes from another computer"
  else
    match (List.find_opt remote headers, List.find_opt passed_on headers) with
    | Some (k, v), _ -> Some (Printf.sprintf "a proxy or tunnel passed it on for a visitor elsewhere (%s: %s)" k (shown v))
    | None, _ when List.exists (fun h -> addresses h <> []) headers -> None
    | None, Some (k, _) -> Some (Printf.sprintf "a proxy or tunnel passed it on without the visitor's address (it sent %s)" k)
    | None, None -> if Http.Request.behind_proxy r then Some (r.peer ^ " is a proxy in TRUSTED_PROXIES, and it didn't send the visitor's address") else None

let is_local r = elsewhere r = None

(** For a refusal: why, after a colon; nothing for the developer *)
let reason r = match elsewhere r with None -> "" | Some why -> ": " ^ why

(** Every browser and tunnel sends Host; a request without one is a program's on this computer. A name the developer
    allowed (LYN_ADMIN_HOSTS) doesn't count: it may be a tunnel's. *)
let asks_for_this_computer (r : Http.Request.t) = match Http.Request.header r "host" with None -> true | Some h -> String.trim h = "" || is_local_host h
