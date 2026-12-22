(** Whether a request comes from this computer, for what only the developer may use: Lyn Studio without a guard, the
    Admin Console when nothing else decides who gets in, and its quick sign-in. The same rule as every Lyn port
    (lyn-php's src/Http/LocalVisitor.php).

    A connection from 127.0.0.1 isn't enough: a tunnel (ngrok, cloudflared) or a reverse proxy runs on this computer
    too, and connects from 127.0.0.1 for a visitor anywhere. Most say whom they connect for in a header, so every address
    in such a header has to be this computer's as well, and X-Forwarded-Host, when sent, a name of this computer or the
    Host itself. Headers can only make a visitor less local: one who connects from elsewhere and sends
    [X-Forwarded-For: 127.0.0.1] stays remote. The address that connected is the request's [peer], never one that
    TRUSTED_PROXIES took from a header ([Http.Request.ip]).

    What passes on no address can't be told from a browser here: raw TCP ([ssh -R], [ngrok tcp], a router's port
    forward), and a proxy that isn't set to send X-Forwarded-For, such as nginx with only [proxy_pass]. *)

(** Headers in which proxies and tunnels name the visitor's address, in the order they are read. lyn-php and lyn-hmr
    read the same ones. *)
let address_headers = [ "x-forwarded-for"; "x-real-ip"; "cf-connecting-ip"; "true-client-ip"; "x-client-ip"; "x-cluster-client-ip"; "fly-client-ip" ]

let digit c = c >= '0' && c <= '9'
let hex c = digit c || (c >= 'a' && c <= 'f') || (c >= 'A' && c <= 'F')
let space c = c = ' ' || c = '\t' || c = '\n' || c = '\r' || c = '\011' || c = '\012'

(** A dotted IPv4 address as its four numbers: exactly four, each 0 to 255, no leading zero (not 127.1, 0177.0.0.1 or
    2130706433) *)
let ipv4 s =
  match String.split_on_char '.' s with
  | [ _; _; _; _ ] as parts ->
      let num p =
        let n = String.length p in
        if n = 0 || n > 3 || (not (String.for_all digit p)) || (n > 1 && p.[0] = '0') then None
        else match int_of_string p with v when v <= 255 -> Some v | _ -> None
      in
      let nums = List.map num parts in
      if List.for_all Option.is_some nums then Some (List.map Option.get nums) else None
  | _ -> None

(** An IPv6 address as its 16 bytes (as written by inet_pton: groups of up to four hex digits, one "::", maybe an
    IPv4 address at the end), or None *)
let ipv6 s =
  let group g = if g <> "" && String.length g <= 4 && String.for_all hex g then Some [ int_of_string ("0x" ^ g) ] else None in
  (* the groups of a part, the last one maybe an IPv4 address (two groups) *)
  let groups ~last part =
    if part = "" then Some []
    else
      let l = String.split_on_char ':' part in
      let n = List.length l in
      let each = List.mapi (fun i g ->
          if last && i = n - 1 && String.contains g '.' then Option.map (fun b -> match b with [ a; b; c; d ] -> [ (a lsl 8) lor b; (c lsl 8) lor d ] | _ -> []) (ipv4 g)
          else group g) l in
      if List.for_all Option.is_some each then Some (List.concat_map Option.get each) else None
  in
  let words =
    match Http.find s "::" 0 with
    | Some i ->
        let left = String.sub s 0 i and right = String.sub s (i + 2) (String.length s - i - 2) in
        if Http.find right "::" 0 <> None then None
        else (
          match (groups ~last:false left, groups ~last:true right) with
          | Some l, Some r when List.length l + List.length r <= 7 -> Some (l @ List.init (8 - List.length l - List.length r) (fun _ -> 0) @ r)
          | _ -> None)
    | None -> ( match groups ~last:true s with Some w when List.length w = 8 -> Some w | _ -> None)
  in
  Option.map (fun w -> List.concat_map (fun x -> [ x lsr 8; x land 255 ]) w) words

(** Whether an address is this computer's: 127.0.0.0/8 or ::1, also written ::ffff:127.0.0.1, or [localhost]. Only a
    whole address counts: not 127.1, 2130706433, [::1] or ::1%lo0. *)
let is_loopback address =
  let a = String.lowercase_ascii (String.trim address) in
  a = "localhost"
  ||
  if String.contains a ':' then
    match ipv6 a with
    | Some b -> (
        let first n = List.filteri (fun i _ -> i < n) b and nth = List.nth b in
        b = List.init 15 (fun _ -> 0) @ [ 1 ] || (first 10 = List.init 10 (fun _ -> 0) && nth 10 = 255 && nth 11 = 255 && nth 12 = 127))
    | None -> false
  else match ipv4 a with Some (127 :: _) -> true | _ -> false

(** The name in a Host header, lowercased, without its port or IPv6 brackets: "[::1]:8080" is "::1" *)
let host_name h =
  let h = String.lowercase_ascii (String.trim h) in
  if String.starts_with ~prefix:"[" h then match String.index_opt h ']' with None | Some 1 -> None | Some e -> Some (String.sub h 1 (e - 1))
  else
    let h = match String.split_on_char ':' h with [ name; _ ] -> name | _ -> h in
    if h = "" then None else Some h

(** Whether a Host header names this computer: localhost, *.localhost, 127.0.0.1 or [::1], with any port *)
let is_local_host h =
  match host_name h with Some n -> n = "localhost" || String.ends_with ~suffix:".localhost" n || is_loopback n | None -> false

(** A header's name as servers that fold names see it: lowercase, and every character but a letter or a digit is '-'
    (X_Forwarded_For and X.Forwarded.For are X-Forwarded-For) *)
let header_name n = String.map (fun c -> match Char.lowercase_ascii c with ('a' .. 'z' | '0' .. '9') as c -> c | _ -> '-') n

(** Whether a header of this name names the visitor's address: one of [address_headers], also glued to what a server
    read before it (a line without a colon, then X-Forwarded-For) *)
let named key h = key = h || (String.length key > String.length h && String.ends_with ~suffix:h key)
let names_address key = List.exists (named key) address_headers

let trim_quotes s =
  let q c = c = ' ' || c = '\t' || c = '"' in
  let n = String.length s in
  let i = ref 0 and j = ref n in
  while !i < n && q s.[!i] do incr i done;
  while !j > !i && q s.[!j - 1] do decr j done;
  String.sub s !i (!j - !i)

(** The address in one hop: alone, 192.0.2.1:4711 or [2001:db8::1]:4711. Anything more isn't an address, and is
    looked at whole: a quote the visitor left open can swallow what the proxy added after it. *)
let hop_address hop =
  let port p = p = "" || (String.length p > 1 && p.[0] = ':' && String.for_all digit (String.sub p 1 (String.length p - 1))) in
  let brackets s = String.contains s '[' || String.contains s ']' in
  let n = String.length hop in
  if n > 0 && hop.[0] = '[' then
    match String.index_opt hop ']' with
    | Some e when e > 1 && (not (brackets (String.sub hop 1 (e - 1)))) && port (String.sub hop (e + 1) (n - e - 1)) -> String.sub hop 1 (e - 1)
    | _ -> hop
  else
    let e = Option.value ~default:n (String.index_opt hop ':') in
    let a = String.sub hop 0 e in
    if a <> "" && (not (brackets a)) && port (String.sub hop e (n - e)) then a else hop

(** Addresses, maybe with a port; anything else ("unknown", "_hidden") counts as remote *)
let has_remote hops = List.exists (fun h -> let h = trim_quotes h in h <> "" && not (is_loopback (hop_address h))) hops

let has_other_host names host =
  List.exists (fun n -> let n = trim_quotes n in n <> "" && (not (is_local_host n)) && host_name n <> host) names

(** The for= values of a Forwarded header (RFC 7239), each as it was written, quotes and all *)
let forwarded_for v =
  let n = String.length v in
  let rec skip i = if i < n && space v.[i] then skip (i + 1) else i in
  (* a for= that starts at i: the value and where it ends *)
  let at i =
    let i = skip i in
    if i + 3 <= n && String.lowercase_ascii (String.sub v i 3) = "for" then
      let i = skip (i + 3) in
      if i < n && v.[i] = '=' then
        let i = skip (i + 1) in
        let closed = if i < n && v.[i] = '"' then String.index_from_opt v (i + 1) '"' else None in
        match closed with
        | Some e -> Some (String.sub v i (e + 1 - i), e + 1)
        | None ->
            let e = ref i in
            while !e < n && v.[!e] <> ';' && v.[!e] <> ',' && not (space v.[!e]) do incr e done;
            Some (String.sub v i (!e - i), !e)
      else None
    else None
  in
  let rec next from = if from >= n then None else if v.[from] = ';' || v.[from] = ',' then Some from else next (from + 1) in
  let rec go from acc =
    match next from with
    | None -> List.rev acc
    | Some s -> ( match at (s + 1) with Some (f, e) -> go e (f :: acc) | None -> go (s + 1) acc)
  in
  match at 0 with Some (f, e) -> go e [ f ] | None -> go 0 []

let rank key =
  let rec find i = function [] -> None | h :: t -> if named key h then Some i else find (i + 1) t in
  match find 0 address_headers with Some i -> i | None -> ( match key with "forwarded" -> 7 | "x-forwarded-host" -> 8 | _ -> 9)

(** At most 100 bytes of a value, printable ASCII only: it goes into a message *)
let shown v = String.map (fun c -> if c >= ' ' && c < '\127' then c else '?') (if String.length v > 100 then String.sub v 0 100 else v)

let shown_name key = String.concat "-" (List.map String.capitalize_ascii (String.split_on_char '-' key))

(** The first header that says the request was made for someone elsewhere, as "Name: value", or None. Every header
    is read, every one sent under the same name too, in a fixed order: the address headers first. *)
let remote_header (headers : (string * string) list) =
  let host = List.find_map (fun (k, v) -> if String.lowercase_ascii k = "host" then Some (host_name v) else None) headers |> Option.join in
  let named = List.map (fun (raw, v) -> let key = header_name raw in (rank key, key <> String.lowercase_ascii raw, raw, key, String.trim v)) headers in
  let named = List.stable_sort (fun (a, x, _, _, _) (b, y, _, _, _) -> compare (a, x) (b, y)) named in
  List.find_map
    (fun (_, _, raw, key, v) ->
      let remote =
        v <> ""
        && (String.exists space raw (* no header has such a name: a server that made one of a folded line *)
           || (if key = "forwarded" then has_remote (forwarded_for v)
              else if key = "x-forwarded-host" then has_other_host (String.split_on_char ',' v) host (* a tunnel that asks for localhost tells the name the visitor used *)
              else names_address key && has_remote (String.split_on_char ',' v)))
      in
      if remote then Some (shown_name key ^ ": " ^ shown v) else None)
    named

(** Whether the request comes from this computer: the connection is loopback, and no header says it was made for
    someone elsewhere *)
let is_local (r : Http.Request.t) = is_loopback r.peer && remote_header r.headers = None

(** For a refusal: which header told, when one did. Otherwise nothing. *)
let reason (r : Http.Request.t) =
  match remote_header r.headers with
  | None -> ""
  | Some h ->
      let why = if String.ends_with ~suffix:": unknown" h then "which gave another host name or hid the address" else h in
      ". This request is from another computer, or came through a proxy or tunnel (" ^ why ^ "): open it at localhost, on the port `lyno serve` shows"

(** Every browser and tunnel sends Host; a request without one is a program's on this computer. A name the developer
    allowed (LYN_ADMIN_HOSTS) doesn't count: it may be a tunnel's. *)
let asks_for_this_computer (r : Http.Request.t) =
  match List.assoc_opt "host" r.headers with None -> true | Some h -> String.trim h = "" || is_local_host h
