(** Lyn Studio at /_lyn/studio: the page every Lyn port shows (lib/ui/studio.html) and the API it calls
    (docs/studio-api.md). Only in development, and only for a browser on this computer, unless the app opens it with
    Studio.enable. Mutations need POST, the X-Lyn-Studio header and the same origin. *)

let prefix = "/_lyn/studio"
let header = "x-lyn-studio"

(* ---- what the app can say ---- *)

let guard : (Http.Request.t -> bool) option ref = ref None
let hosts : string list ref = ref []
let in_production = ref false

(** Opens Studio to whom guard lets in (exactly true), also in production when production is true, and at the host
    names given *)
let enable ?guard:g ?(allowed_hosts = []) ?(production = false) () =
  (match g with Some f -> guard := Some f | None -> ());
  hosts := allowed_hosts;
  in_production := production

(* ---- answers ---- *)

let json ?(status = 200) (j : Json.t) = Http.Response.json ~status j |> Http.Response.with_header "Cache-Control" "no-store"

(** Every message goes through the one masking function: also a refusal can repeat an address with its password *)
let error status m = json ~status (Obj [ ("error", Str (Mask.message m)) ])

exception Answer of Http.Response.t

let stop status m = raise (Answer (error status m))

(* ---- guards ---- *)

let host_name = Local_visitor.host_name

let is_ipv4 h =
  match String.split_on_char '.' h with
  | [ _; _; _; _ ] as l -> List.for_all (fun p -> p <> "" && String.length p <= 3 && String.for_all (fun c -> c >= '0' && c <= '9') p && int_of_string p <= 255) l
  | _ -> false

let is_ipv6 h = String.contains h ':' && String.for_all (fun c -> match c with '0' .. '9' | 'a' .. 'f' | ':' | '.' -> true | _ -> false) h
let is_ip h = is_ipv4 h || is_ipv6 h

(** The host names the developer allowed: in .env or the environment (comma-separated), and in the app's code *)
let names_allowed env extra =
  let from_env = List.concat_map (fun v -> String.split_on_char ',' v) (List.filter_map Fun.id [ Hashtbl.find_opt Config.file env; Sys.getenv_opt env ]) in
  List.sort_uniq compare (List.filter_map (fun h -> if String.trim h = "" then None else host_name h) (extra @ from_env))

(** A Host, Origin or Sec-Fetch-Site that isn't text (not UTF-8, or with a NUL), in any of its lines: refused before
    anything reads it *)
let unreadable (r : Http.Request.t) =
  List.exists (fun (k, v) -> List.mem k [ "host"; "origin"; "sec-fetch-site" ] && ((not (String.is_valid_utf_8 v)) || String.contains v '\000')) r.headers

let unreadable_error = "The Host, Origin and Sec-Fetch-Site headers have to be text (UTF-8, without NUL)"

(** DNS rebinding: a page on another site that points its own name at 127.0.0.1 gives itself away by Host *)
(** The Host name a request is refused for, if it is: with [guarded] and no allowed names nothing is checked, with
    [guarded] only the allowed names pass, else also localhost, *.localhost and IP addresses. No Host passes. *)
let refused_host ~env ~guarded ~extra (r : Http.Request.t) =
  let allowed = names_allowed env extra in
  if guarded && allowed = [] then None
  else
    match Http.Request.header r "host" with
    | None -> None
    | Some raw when String.trim raw = "" -> None
    | Some raw -> (
        let name = host_name raw in
        match name with
        | Some n when List.mem n allowed -> None
        | Some n when (not guarded) && (n = "localhost" || String.ends_with ~suffix:".localhost" n || is_ip n) -> None
        | _ -> Some (Option.value ~default:(String.trim raw) name))

let host_error ~env ~guarded ~extra ~what r =
  Option.map
    (fun shown ->
      Printf.sprintf
        "%s doesn't answer to the host name '%s': only to localhost, *.localhost, IP addresses and the names you allow, so that a page on another site can't reach it through DNS rebinding. To open it at this name, add %s=%s to .env"
        what shown env shown)
    (refused_host ~env ~guarded ~extra r)

let has_port hp = if hp <> "" && hp.[0] = '[' then (match String.index_opt hp ']' with Some e -> e + 1 < String.length hp && hp.[e + 1] = ':' | None -> false) else String.contains hp ':'

(** An origin's host:port, with the scheme's port when it names none *)
let origin_host o =
  match Http.find o "://" 0 with
  | None -> None
  | Some i ->
      let scheme = String.lowercase_ascii (String.sub o 0 i) in
      let rest = String.sub o (i + 3) (String.length o - i - 3) in
      let hp = String.lowercase_ascii (match String.index_opt rest '/' with Some j -> String.sub rest 0 j | None -> rest) in
      if hp = "" then None else Some (if has_port hp then hp else hp ^ ":" ^ if scheme = "https" then "443" else "80")

let with_port host origin = if has_port host then host else host ^ ":" ^ if String.starts_with ~prefix:"https:" (String.lowercase_ascii origin) then "443" else "80"

(** An Origin (other than "null") that isn't this host *)
let cross_origin (r : Http.Request.t) =
  match List.filter_map (fun (k, v) -> if k = "origin" then Some v else None) r.headers with
  | [] | [ "null" ] -> false
  | _ :: _ :: _ -> true (* no browser sends two *)
  | o :: _ -> (
      let host = String.lowercase_ascii (String.trim (Option.value ~default:"" (Http.Request.header r "host"))) in
      match origin_host o with Some oh -> host = "" || oh <> with_port host o | None -> true)

(** What Sec-Fetch-Site says, lowercased; two lines (no browser sends two) read as one value no browser sends *)
let fetch_site (r : Http.Request.t) =
  match List.filter_map (fun (k, v) -> if k = "sec-fetch-site" then Some (String.lowercase_ascii (String.trim v)) else None) r.headers with
  | [] -> None
  | l -> Some (String.concat ", " l)

(** A call from Studio's own page: X-Lyn-Studio: 1, not from another site *)
let studio_call r f =
  if Http.Request.header r header <> Some "1" then error 403 "Missing X-Lyn-Studio header"
  else if (match fetch_site r with Some s -> s <> "same-origin" && s <> "none" | None -> false) then error 403 "Cross-site requests to Lyn Studio are not allowed"
  else if cross_origin r then error 403 "Cross-origin requests to Lyn Studio are not allowed"
  else f ()

let mutation (r : Http.Request.t) f =
  if r.meth <> "POST" then error 405 "Method Not Allowed" |> Http.Response.with_header "Allow" "POST" else studio_call r f

(** A page in Studio's own iframe, which can't carry a header: the browser must say it is from the same origin *)
let frame (r : Http.Request.t) f =
  if fetch_site r <> Some "same-origin" then Http.Response.text ~status:403 "Lyn Studio only shows this page inside Studio itself (it needs a browser that sends Sec-Fetch-Site: same-origin)."
  else if cross_origin r then error 403 "Cross-origin requests to Lyn Studio are not allowed"
  else f ()

(* ---- the page ---- *)

(** Fills the placeholders in one pass: a value that holds another placeholder's name stays as it is *)
let fill (page : string) (vars : (string * string) list) =
  let n = String.length page in
  let b = Buffer.create (n + 1024) in
  let rec go i =
    if i < n then
      match if page.[i] = '_' then List.find_opt (fun (k, _) -> i + String.length k <= n && String.sub page i (String.length k) = k) vars else None with
      | Some (k, v) -> Buffer.add_string b v; go (i + String.length k)
      | None -> Buffer.add_char b page.[i]; go (i + 1)
  in
  go 0;
  Buffer.contents b

(** studio.html with the graph view in its one placeholder *)
let page_html () = fill Shared_ui.studio [ ("__STUDIO_GRAPH_JS__", Shared_ui.studio_graph) ]

(** What the page needs, and nothing else: its own inline code and styles, this server, its own iframes (the
    component demos), and the preview pictures of the Online Explorer, which are on GitHub *)
let csp =
  "default-src 'none'; script-src 'unsafe-inline'; style-src 'unsafe-inline'; img-src 'self' data: https://raw.githubusercontent.com; connect-src 'self'; frame-src 'self'; form-action 'self'; base-uri 'none'; frame-ancestors 'none'"

let page () =
  Http.Response.html (page_html ())
  |> Http.Response.with_header "Cache-Control" "no-store"
  |> Http.Response.with_header "X-Content-Type-Options" "nosniff"
  |> Http.Response.with_header "X-Frame-Options" "DENY"
  |> Http.Response.with_header "Referrer-Policy" "no-referrer"
  |> Http.Response.with_header "Content-Security-Policy" csp

(* ---- what the compiler wrote ---- *)

let read_file p = In_channel.with_open_bin p In_channel.input_all

(** .lyn-cache/studio.json, which `lyno serve` writes after each build *)
let data () : Json.t =
  match Sys.getenv_opt "LYN_STUDIO_DATA" with
  | None | Some "" -> Obj []
  | Some p -> ( match read_file p with s -> ( match Json.parse s with Ok j -> j | Error _ -> Obj []) | exception Sys_error _ -> Obj [])

let list d k = Json.get_array d k
let field (j : Json.t) k = Option.value ~default:Json.Null (Json.get j k)
let find_by d k key value = List.find_opt (fun j -> Json.get j key = Some (Json.Str value)) (list d k)

(** What `lyno serve` made of the component graph *)
let graph () =
  match Option.value ~default:"" (Sys.getenv_opt "LYN_GRAPH") with
  | "" -> error 500 "the component graph is made by `lyno serve`, and this program wasn't started by it"
  | p -> (
      match read_file p with
      | s -> Http.Response.make ~status:(if String.starts_with ~prefix:"{\"error\"" s then 500 else 200) ~kind:"application/json; charset=utf-8" s |> Http.Response.with_header "Cache-Control" "no-store"
      | exception Sys_error _ -> error 500 "lyno serve hasn't made the component graph yet")

(* ---- the parts ---- *)

let str s = Json.Str s
let strs l = Json.Arr (List.map str l)

let attributes guards =
  List.map
    (function
      | Guard.Auth -> "[@auth]" | Permission p -> Printf.sprintf "[@permission %S]" p | Role r -> Printf.sprintf "[@role %S]" r | Rate (n, s) -> Printf.sprintf "[@rate_limit %d, %d]" n s
      | Public -> "[@public]")
    guards

let protected guards = List.exists (function Guard.Auth | Permission _ | Role _ -> true | _ -> false) guards

let secret_key = Mask.secret_key

(** The ends of a value, by character, and its middle hidden; a short value hidden whole *)
let mask_middle v =
  let n = String.length v in
  let rec chars i acc =
    if i >= n then List.rev acc
    else
      let c = Char.code v.[i] in
      let len = min (n - i) (if c < 0x80 then 1 else if c < 0xE0 then 2 else if c < 0xF0 then 3 else 4) in
      chars (i + len) (String.sub v i len :: acc)
  in
  let cs = chars 0 [] in
  let len = List.length cs in
  if len < 8 then "••••••••"
  else
    let keep = if len >= 16 then 4 else 2 in
    String.concat "" (List.filteri (fun i _ -> i < keep) cs) ^ "••••••••" ^ String.concat "" (List.filteri (fun i _ -> i >= len - keep) cs)

let env_json () : Json.t =
  let l = Hashtbl.fold (fun k v l -> (k, v) :: l) Config.file [] |> List.sort compare in
  Arr (List.map (fun (k, v) -> let s = secret_key k && v <> "" in Json.Obj [ ("key", Str k); ("value", Str (if s then mask_middle v else v)); ("masked", Bool s) ]) l)

(** Whether the app has a database: its file is there, or it is open *)
let connected () = !Sql.opened <> None || (match Sql.path () with ":memory:" -> false | p -> Sys.file_exists p)

let tables () = if connected () then Sql.tables () else []

let not_connected () = stop 400 "Database is not connected"
let need_database () = if not (connected ()) then not_connected ()

(** The connection that is asked for: there is one, "default" *)
let connection = function
  | "" | "default" -> ()
  | name -> stop 404 (Printf.sprintf "No connection is called \"%s\"" (Mask.cut 100 (Json.sanitize_utf8 name)))

let quote_ident s = "\"" ^ String.concat "\"\"" (String.split_on_char '"' s) ^ "\""

let columns table : Json.t list =
  Sql.all "SELECT * FROM pragma_table_info(?)" [ `Text table ] (fun r ->
      Json.Obj
        [ ("name", Str (Sql.text r "name")); ("type", Str (Sql.text r "type")); ("nullable", Bool (Sql.int r "notnull" = 0));
          (* SQLite gives a default as the text of its SQL, or NULL *)
          ("default", match Sql.cell r "dflt_value" with Sqlite.Null -> Null | _ -> Str (Sql.text r "dflt_value")); ("pk", Bool (Sql.int r "pk" > 0)) ])

(** A cell for the page: a whole number past 2^53 as a text (JavaScript would round it), a binary value as a text that
    says so *)
let value : Sqlite.sql_val -> Json.t = function
  | Null -> Null
  | Int i when Int64.abs i > 9007199254740991L || i = Int64.min_int -> Str (Int64.to_string i)
  | Int i -> Int i
  | Float f -> Float f
  | Text s -> Str s
  | Blob b -> Str (Printf.sprintf "<%d bytes>" (String.length b))
let row_json (r : Sql.row) : Json.t = Obj (List.map (fun (k, v) -> (k, value v)) r.cells)

(** The body: a JSON object (an empty body is one without fields), else 400 *)
let body_json (r : Http.Request.t) =
  if String.trim r.body = "" then Json.Obj []
  else match Json.parse r.body with Ok (Obj _ as j) -> j | _ -> stop 400 "Send a JSON object"

(** A field: a text (a number is written as one); a list, an object or a flag is 422, naming the field *)
let arg_string j k =
  match Json.get j k with
  | None | Some Null -> ""
  | Some (Str s) -> String.trim s
  | Some (Int i) -> Int64.to_string i
  | Some (Float f) -> Json.to_string (Float f)
  | Some _ -> stop 422 (k ^ ": has to be a text")

(** A flag: on only for true (or 1) *)
let arg_bool j k =
  match Json.get j k with
  | Some (Bool b) -> b
  | Some (Int 1L) -> true
  | None | Some (Null | Int _ | Float _ | Str _) -> false
  | Some _ -> stop 422 (k ^ ": has to be true or false")

let arg_int j k =
  match Json.get j k with
  | None | Some Null -> None
  | Some (Int i) -> Some (Int64.to_int i)
  | Some (Float f) when Float.is_integer f -> Some (int_of_float f)
  | Some (Str s) when String.trim s <> "" && String.for_all (fun c -> c >= '0' && c <= '9') (String.trim s) && String.length (String.trim s) < 10 -> Some (int_of_string (String.trim s))
  | Some _ -> stop 422 (k ^ ": has to be a whole number")
let query (r : Http.Request.t) k = String.trim (Option.value ~default:"" (List.assoc_opt k r.query))

let round2 x = Float.round (x *. 100.) /. 100.
let is_page (x : Page.route) = match x.answer with Page _ -> true | _ -> false

(* ---- actions ---- *)

let overview () =
  let t0 = Unix.gettimeofday () in
  let d = data () in
  let refresh = (Unix.gettimeofday () -. t0) *. 1000. in
  let comps = list d "components" in
  let interactive = List.length (List.filter (fun c -> Json.get c "interactive" = Some (Bool true)) comps) in
  let entries = Profiler.all () in
  let errors = List.length (List.filter (fun e -> Json.get_int e "status" >= 500 || (match Json.get e "error" with Some (Str _) -> true | _ -> false)) entries) in
  let pages = List.filter is_page !Page.routes in
  (* the first thing the page asks for, and without it it shows nothing: a database that can't be reached is no error here *)
  let there = connected () in
  let count () = try Some (List.length (Sql.tables ())) with _ -> None in
  let tables = if there then count () else None in
  json
    (Obj
       [ ("root", Str (Sys.getcwd ())); ("navigation", Str (if App.it.spa then "spa" else "mpa")); ("filesCount", Json.int (List.length (list d "files")));
         ("componentsCount", Json.int (List.length comps)); ("interactiveComponentsCount", Json.int interactive); ("staticComponentsCount", Json.int (List.length comps - interactive));
         ("pagesCount", Json.int (List.length pages)); ("endpointsCount", Json.int (List.length !Page.routes - List.length pages)); ("serverFunctionsCount", Json.int (Hashtbl.length Rpc.all));
         ("dbConnected", Bool (tables <> None)); ("dbDriver", if there then Str "sqlite" else Null); ("tablesCount", Json.int (Option.value ~default:0 tables)); ("recentRequests", Json.int (List.length entries));
         ("recentErrors", Json.int errors); ("lastCompile", field d "lastCompile"); ("refreshMs", Float (round2 refresh)); ("env", env_json ()); ("framework", Port_info.framework ());
         ("features", strs (Port_info.studio_features ())); ("text", Port_info.studio_text ()) ])

let routes () =
  let d = data () in
  let pages, endpoints = List.partition is_page !Page.routes in
  let page (x : Page.route) =
    let m = find_by d "pages" "component" x.name in
    Json.Obj [ ("method", Str "GET"); ("path", Str x.path); ("component", Str x.name); ("layouts", match m with Some m -> field m "layouts" | None -> Arr []); ("attributes", strs (attributes x.guards)) ]
  in
  let endpoint (x : Page.route) =
    let m = find_by d "endpoints" "function" x.name in
    Json.Obj [ ("method", Str x.meth); ("path", Str x.path); ("function", Str x.name); ("params", match m with Some m -> field m "params" | None -> Arr []); ("attributes", strs (attributes x.guards)) ]
  in
  let fns = List.sort compare (Hashtbl.fold (fun n (f : Rpc.fn) l -> (n, f) :: l) Rpc.all []) in
  let fn (n, (f : Rpc.fn)) =
    let m = find_by d "serverFunctions" "function" n in
    let g k dflt = match m with Some m -> field m k | None -> dflt in
    Json.Obj
      [ ("function", Str n); ("path", g "path" (Str "")); ("line", g "line" (Json.int 0)); ("callers", g "callers" (Arr []));
        ("params", g "params" (Arr (List.map (fun p -> Json.Obj [ ("name", Str p); ("type", Str "Json.t"); ("optional", Bool false) ]) f.names)));
        ("signature", g "signature" (Str n)); ("attributes", strs (attributes f.guards)) ]
  in
  json (Obj [ ("pages", Arr (List.map page pages)); ("endpoints", Arr (List.map endpoint endpoints)); ("serverFunctions", Arr (List.map fn fns)) ])

let builtin : Json.t =
  Arr
    (List.map
       (fun (n, u, d) -> Json.Obj [ ("name", Str n); ("usage", Str u); ("description", Str d) ])
       [ ("[@auth]", "[@auth] let save ~title () = ...", "Only for who is signed in: a page sends a guest to lyn.json's \"login\", a server function or endpoint answers 401");
         ("[@permission]", "[@permission \"tasks.edit\"]", "Needs the permission (lyn.json's \"roles\", or the Admin Console's Access Control): 403 otherwise");
         ("[@role]", "[@role \"admin\"]", "Only for users whose role is one of those named: 403 otherwise");
         ("[@rate_limit]", "[@rate_limit 5, 60]", "At most 5 calls in 60 seconds from one address: 429 otherwise");
         ("[@public]", "[@server] [@public] let search q = ...", "For everybody, on purpose: a server function without a guard is a mistake");
         ("Security headers", "(always on)", "Content-Security-Policy with a nonce per page, X-Content-Type-Options, X-Frame-Options, Referrer-Policy, and HSTS over HTTPS");
         ("Middleware.use", "Middleware.use ~name:\"timing\" (fun next r -> next r)", "Runs your function around every request") ])

let middlewares () =
  let row kind meth target symbol guards =
    Json.Obj [ ("kind", Str kind); ("method", Str meth); ("target", Str target); ("symbol", Str symbol); ("middlewares", strs (attributes guards)); ("protected", Bool (protected guards)) ]
  in
  let pages, endpoints = List.partition is_page !Page.routes in
  let rpcs = List.sort compare (Hashtbl.fold (fun n (f : Rpc.fn) l -> (n, f) :: l) Rpc.all []) in
  json
    (Obj
       [ ("global", strs (Middleware.names ())); ("builtin", builtin);
         ( "routes",
           Arr
             (List.map (fun (x : Page.route) -> row "page" "GET" x.path x.name x.guards) pages
             @ List.map (fun (x : Page.route) -> row "endpoint" x.meth x.path x.name x.guards) endpoints
             @ List.map (fun (n, (f : Rpc.fn)) -> row "rpc" "RPC" (n ^ "()") n f.guards) rpcs) ) ])

let current_user () : Json.t = match Auth.current () with Some u -> Auth.user_json u | None -> Null

let impersonation_fields () : (string * Json.t) list =
  let by = Auth.impersonator () in
  [ ("currentUser", current_user ()); ("isImpersonating", Bool (by <> None)); ("impersonatorId", match by with Some "" | None -> Null | Some b -> Str b) ]

let impersonation_state () = Json.Obj (("ok", Json.Bool true) :: impersonation_fields ())

let impersonation () =
  let accounts = if connected () || !Auth.lister <> None then Auth.all_accounts 50 else [] in
  json (Obj (impersonation_fields () @ [ ("accounts", Arr (List.map Auth.user_json accounts)) ]))

let impersonate_start r =
  let b = body_json r in
  let id = arg_string b "id" and email = String.lowercase_ascii (arg_string b "email") in
  if id = "" && email = "" then raise (Answer (error 400 "Specify an account id or email to impersonate"));
  let given s f = if s = "" then None else f s in
  let target = match given id Auth.account with Some u -> Some u | None -> ( match given email Auth.account_by_email with Some u -> Some u | None -> given id Auth.find) in
  let id = match target with Some u -> u.id | None -> raise (Answer (error 404 (if id <> "" then Printf.sprintf "No account has the id %s" id else Printf.sprintf "No account has the email %s" email))) in
  (* the account is there, but the app can't sign in as it (no Auth.users): it decides itself who is signed in *)
  (try ignore (Auth.impersonate id) with Failure m -> raise (Answer (error 409 m)));
  json (impersonation_state ())

let impersonate_stop () = Auth.stop_impersonating (); json (impersonation_state ())

let env_reveal r =
  let k = arg_string (body_json r) "key" in
  match if k = "" then None else Hashtbl.find_opt Config.file k with
  | None -> error 404 "Unknown .env variable"
  | Some v -> json (Obj [ ("key", Str k); ("value", Str v) ])

let db_tables (r : Http.Request.t) =
  connection (query r "connection");
  if not (connected ()) then json (Obj [ ("connected", Bool false); ("tables", Arr []) ])
  else
    json
      (Obj
         [ ("connected", Bool true); ("driver", Str "sqlite");
           ("tables",
             Arr
               (List.map
                  (fun t ->
                    match (Sql.count ("SELECT count(*) FROM " ^ quote_ident t) [], columns t) with
                    | n, cols -> Json.Obj [ ("name", Str t); ("rows", Json.int n); ("columns", Arr cols) ]
                    | exception Failure m -> Json.Obj [ ("name", Str t); ("rows", Null); ("columns", Arr []); ("error", Str (Mask.message m)) ])
                  (tables ()))) ])

let db_rows (r : Http.Request.t) =
  connection (query r "connection");
  need_database ();
    let t = query r "table" in
    if t = "" || not (List.mem t (tables ())) then error 404 "Unknown table"
    else
      let page = max 1 (Option.value ~default:1 (int_of_string_opt (query r "page"))) in
      let per = max 1 (min 100 (Option.value ~default:25 (int_of_string_opt (query r "perPage")))) in
      let total = Sql.count ("SELECT count(*) FROM " ^ quote_ident t) [] in
      let items = Sql.all (Printf.sprintf "SELECT * FROM %s LIMIT ? OFFSET ?" (quote_ident t)) [ `Int per; `Int ((page - 1) * per) ] row_json in
      let last = max 1 ((total + per - 1) / per) in
      json
        (Obj
           [ ("items", Arr items); ("total", Json.int total); ("page", Json.int page); ("perPage", Json.int per); ("lastPage", Json.int last); ("hasMore", Bool (page < last));
             ("columns", Arr (columns t)) ])

(** Where a statement's next word starts, after blanks and comments, and the word in capitals *)
let rec word_at s i =
  let n = String.length s in
  if i >= n then (n, "")
  else
    match s.[i] with
    | ' ' | '\t' .. '\r' | ';' -> word_at s (i + 1)
    | '-' when i + 1 < n && s.[i + 1] = '-' -> word_at s (match String.index_from_opt s i '\n' with Some e -> e + 1 | None -> n)
    | '/' when i + 1 < n && s.[i + 1] = '*' -> word_at s (match Http.find s "*/" (i + 2) with Some e -> e + 2 | None -> n)
    | _ -> let rec stop j = if j < n && (match s.[j] with 'a' .. 'z' | 'A' .. 'Z' -> true | _ -> false) then stop (j + 1) else j in let e = stop i in (i, String.uppercase_ascii (String.sub s i (max 1 (e - i))))

(** Why a statement doesn't count as one that only reads, by its first words. Before SQLite sees it: that carries out some
    as it reads them (PRAGMA foreign_keys = 0), and calls others read-only (BEGIN, ATTACH). *)
let rec not_a_read ?(explained = false) s i =
  match word_at s i with
  | _, "" -> Some "it has no statement"
  | _, ("SELECT" | "WITH" | "VALUES") -> None
  | i, "EXPLAIN" when not explained -> (
      match word_at s (i + 7) with
      | j, "QUERY" -> let k, w = word_at s (j + 5) in not_a_read ~explained:true s (if w = "PLAN" then k + 4 else k)
      | j, _ -> not_a_read ~explained:true s j)
  | _, ("INSERT" | "UPDATE" | "DELETE" | "REPLACE" | "CREATE" | "DROP" | "ALTER") -> Some "it changes the database"
  | _ -> Some "it isn't a SELECT"

(** How long one of its statements may take. One that has no end would hold the database, and outlive the server. *)
let query_seconds = ref 10.

(** SQL Runner: one statement that only reads runs at once; anything else only with "Allow write queries" *)
let db_query r =
  let b = body_json r in
  let sql = arg_string b "sql" and allow = arg_bool b "allowWrite" in
  let too_long () = stop 422 (Printf.sprintf "Stopped after %g seconds: that is the most a statement has here" !query_seconds) in
  connection (arg_string b "connection");
  need_database ();
  if sql = "" then error 400 "SQL query is required"
  else
    let problem =
      match not_a_read sql 0 with
      | Some p -> Some p
      | None -> let count, readonly = Sql.looking ~apart:true (fun () -> Sql.using (fun db -> Sqlite.inspect db sql)) in if count > 1 then Some "it is more than one statement" else if not readonly then Some "it changes the database" else None
    in
    let ms t0 = Json.Float (round2 ((Unix.gettimeofday () -. t0) *. 1000.)) in
    match problem with
    | Some p when not allow -> error 403 (Printf.sprintf "Not run, because %s. To run it anyway, enable \"Allow write queries\"" p)
    | Some _ ->
        let t0 = Unix.gettimeofday () in
        let changed = ref 0 in
        let run () = Sql.using (fun db -> let before = Sqlite.total_changes db in Sqlite.limited db !query_seconds (fun () -> Sql.batch sql); changed := Sqlite.total_changes db - before) in
        if (try snd (Sql.without_leftovers run) with Sqlite.Too_long -> too_long ()) then error 422 "This began a transaction and didn't end it, so what it did since then was rolled back. End it with COMMIT"
        else json (Obj [ ("type", Str "statement"); ("affected", Json.int !changed); ("durationMs", ms t0) ])
    | None ->
        let t0 = Unix.gettimeofday () in
        (* on a connection of its own, so that the app's requests don't wait for it. Only the rows that are shown are kept. *)
        let rows, count =
          try Sql.looking ~apart:true (fun () -> Sql.using (fun db -> Sqlite.limited db !query_seconds (fun () -> Sqlite.query_first db 200 sql []))) with Sqlite.Too_long -> too_long ()
        in
        json (Obj [ ("type", Str "select"); ("rows", Arr (List.map (fun cells -> row_json { Sql.cells }) rows)); ("count", Json.int count); ("durationMs", ms t0) ])

(** The migrations of database/migrations, after those of Sql.migrate in the app's code *)
let migration_list () : Json.t =
  let files = Option.value ~default:[] (Json.as_array (Migrator.status ())) in
  let coded =
    if List.mem "lyn_migrations" (Sql.tables ()) then
      Sql.all "SELECT name, at FROM lyn_migrations ORDER BY rowid" [] (fun r ->
          Json.Obj [ ("migration", Str (Sql.text r "name" ^ " (Sql.migrate)")); ("status", Str "ran"); ("batch", Json.int 0); ("ran_at", Str (Queue.iso (float_of_int (Sql.int r "at")))) ])
    else []
  in
  Arr (coded @ files)

let migrations (r : Http.Request.t) =
  connection (query r "connection");
  if not (connected ()) then json (Obj [ ("connected", Bool false); ("migrations", Arr []) ])
  else json (Obj [ ("connected", Bool true); ("directory", Str !Migrator.dir); ("runnable", Bool true); ("migrations", migration_list ()) ])

(** One of the two that change the tables; those that ran before one failed stay, and are in the list *)
let migrate r key f =
  connection (arg_string (body_json r) "connection");
  need_database ();
  let names = f () in
  json (Obj [ ("ok", Bool true); (key, strs names); ("migrations", migration_list ()) ])

let queue () =
  let empty = Json.Obj [ ("pending", Json.int 0); ("delayed", Json.int 0); ("reserved", Json.int 0); ("failed", Json.int 0); ("queues", Obj []) ] in
  let answer connected initialized stats jobs failed progress = json (Obj [ ("connected", Bool connected); ("initialized", Bool initialized); ("stats", stats); ("jobs", jobs); ("failed", failed); ("progress", progress) ]) in
  if not (connected ()) then answer false false Null (Arr []) (Arr []) (Arr [])
  else if not (Queue.there ()) then answer true false empty (Arr []) (Arr []) (Arr [])
  else answer true true (Queue.stats ()) (Queue.waiting 50) (Queue.failed 50) (Queue.progresses 25)

let queue_work r =
  let b = body_json r in
  need_database ();
  let queues = List.filter (( <> ) "") (List.map String.trim (String.split_on_char ',' (arg_string b "queue"))) in
  let most = max 1 (min 100 (Option.value ~default:25 (arg_int b "maxJobs"))) in
  let n = Queue.work_some ~queues most in
  json (Obj [ ("ok", Bool true); ("processed", Json.int n); ("stats", Queue.stats ()) ])

(** An id as it was sent, a number or a text, and as the text it is compared by *)
let sent_id b =
  match Json.get b "id" with
  | None | Some Null -> None
  | Some (Int i as j) -> Some (j, Int64.to_string i)
  | Some (Str s as j) when s <> "" -> Some (j, s)
  | Some (Str _) -> None
  | Some _ -> stop 422 "id: has to be a number or a text"

(** Failed jobs, all of them or one *)
let queue_failed r key ~all ~one =
  let b = body_json r in
  need_database ();
  let done_ n more = json (Obj ([ ("ok", Json.Bool true); (key, Json.int n) ] @ more @ [ ("stats", Queue.stats ()) ])) in
  if arg_bool b "all" then done_ (all ()) []
  else
    match sent_id b with
    | None -> error 400 "Specify a failed job id or all=true"
    | Some (sent, id) -> if one id then done_ 1 (if key = "retried" then [ ("jobId", sent) ] else []) else error 404 (Printf.sprintf "No failed job has the id %s" id)

let queue_retry r = queue_failed r "retried" ~all:Queue.retry_all ~one:Queue.retry_id
let queue_forget r = queue_failed r "removed" ~all:Queue.forget_failed ~one:Queue.forget_id

(* ---- activity: what the app does when nobody looks at it ---- *)

let rec first n = function x :: l when n > 0 -> x :: first (n - 1) l | _ -> []

(** The channels something was sent on, and the last events: that is all the server keeps of them *)
let live () =
  let kept = Live.kept () in
  let seen = Hashtbl.create 16 in
  let names = List.filter_map (fun (e : Live.event) -> if Hashtbl.mem seen e.channel then None else (Hashtbl.replace seen e.channel (); Some e.channel)) kept in
  json
    (Obj
       [ ("transport", Str "memory"); ("scope", Str "process"); ("history", Str "all"); ("payloads", Bool false); ("error", Null);
         ("channels", Arr (List.map (fun c -> Json.Obj [ ("name", Str c); ("pattern", Bool false); ("subscribers", Null) ]) (first 200 names)));
         ("events", Arr (List.map (fun (e : Live.event) -> Json.Obj [ ("id", Json.int e.id); ("channel", Str e.channel); ("event", Null); ("payload", Null); ("createdAt", Json.int (int_of_float e.at)) ]) (first 50 kept))) ])

let live_send r =
  let b = body_json r in
  let channel = arg_string b "channel" and payload = arg_string b "payload" in
  if channel = "" then error 400 "A channel is required"
  else if payload <> "" then error 422 "Channels carry no payload here"
  else (Live.send channel; json (Obj [ ("ok", Bool true); ("registered", Bool true) ]))

let schedules () = json (Obj [ ("scope", Str "process"); ("tasks", Schedule.json ()) ])

(** What Run now says of a run. One that goes on after the answer ("running") is no error. *)
let how_it_went (x : Schedule.ended) =
  json
    (Obj
       [ ("ok", Bool (x.status = "ran" || x.status = "running")); ("status", Str x.status); ("durationMs", match x.ms with Some ms -> Float (round2 ms) | None -> Null);
         ("error", match x.error with Some m -> Str m | None -> Null) ])

let schedules_run r =
  match sent_id (body_json r) with
  | None -> error 400 "An id is required"
  | Some (_, id) -> (
      match List.find_opt (fun (t : Schedule.task) -> t.id = id) !Schedule.tasks with
      | None -> error 404 "No task has this id"
      | Some t -> how_it_went (Schedule.run_now t))

(** A mail for the list: without its texts *)
let mail () =
  let line (id, m) = Json.Obj (("id", Json.Str id) :: List.map (fun k -> (k, field m k)) [ "sentAt"; "to"; "recipients"; "subject"; "transport"; "status"; "error" ]) in
  json (Obj [ ("scope", Str "shared"); ("messages", Arr (List.map line (Activity.mails ()))) ])

let mail_message (r : Http.Request.t) =
  match query r "id" with
  | "" -> error 400 "An id is required"
  | id -> (
      (* compared with those there are, never made into a file's name *)
      match List.assoc_opt id (Activity.mails ()) with
      | Some (Obj l) -> json (Obj (("id", Str id) :: l))
      | _ -> error 404 "This mail is no longer kept")

let mail_clear () = Activity.clear_mails (); json (Obj [ ("ok", Bool true) ])

(** The keys of the caches, never the values: those may be what one visitor saw *)
let cache () =
  let entries, err = match Cache.entries () with l -> (l, Json.Null) | exception e -> ([], Json.Str (Mask.error e)) in
  json
    (Obj
       [ ("store", Str "memory"); ("listed", Bool true);
         ("entries", Arr (List.map (fun (k, until, n) -> Json.Obj [ ("key", Str k); ("bytes", Json.int n); ("expiresAt", Json.int (int_of_float until)) ]) entries));
         ("now", Json.int (int_of_float (Unix.time ()))); ("error", err) ])

let cache_forget r = match arg_string (body_json r) "key" with "" -> error 422 "Missing key" | k -> json (Obj [ ("ok", Bool (Cache.forget_entry k)) ])

(** The problems, and how many each file has: every file that was read, and any other that a problem names *)
let diagnostics () =
  let d = data () in
  let problems = list d "problems" in
  let files = List.filter_map Json.as_string (list d "files") in
  let counts = Hashtbl.create 64 in
  let name j = Json.get_string j "file" in
  List.iter (fun f -> Hashtbl.replace counts f (0, 0)) files;
  List.iter
    (fun p ->
      let e, w = Option.value ~default:(0, 0) (Hashtbl.find_opt counts (name p)) in
      Hashtbl.replace counts (name p) (if Json.get p "severity" = Some (Str "warning") then (e, w + 1) else (e + 1, w)))
    (List.filter (fun p -> name p <> "") problems);
  let rows = List.sort (fun (f, (e, w)) (f', (e', w')) -> compare (-e, -w, f) (-e', -w', f')) (List.of_seq (Hashtbl.to_seq counts)) in
  json
    (Obj
       ([ ("files", Json.int (List.length files)) ]
       @ (if files = [] then [] (* it isn't known *) else [ ("checked", Json.Arr (List.map (fun (f, (e, w)) -> Json.Obj [ ("file", Str f); ("errors", Json.int e); ("warnings", Json.int w) ]) rows)) ])
       @ [ ("problems", Json.Arr problems) ]))

let services () = json (Obj [ ("self", Str (Mesh.self_name ())); ("services", Mesh.json ()) ])

(* ---- the UI kit and the generators ---- *)

let rel p = let cwd = Sys.getcwd () ^ "/" in if String.starts_with ~prefix:cwd p then String.sub p (String.length cwd) (String.length p - String.length cwd) else p
let components_ns () = Ui_kit.module_path App.it.components
let project_files () = List.filter_map (function Json.Str s -> Some s | _ -> None) (list (data ()) "files")

let ui_catalog () =
  (* names the CRUD form suggests: without the database the catalog is there all the same *)
  let tables = try tables () with Failure _ -> [] in
  json
    (Obj
       [ ( "catalog",
           Arr
             (List.map
                (fun (k : Ui_kit.kit) ->
                  Json.Obj
                    [ ("name", Str k.name); ("version", Str k.version); ("category", Str k.category); ("description", Str k.description); ("tags", strs k.tags);
                      ("installed", Bool (Sys.file_exists (Ui_kit.target App.it.components k.name))) ])
                Ui_kit.catalog) );
         ("componentsDir", Str App.it.components); ("componentsNamespace", Str (components_ns ()));
         ("tables", strs (List.filter (fun t -> not (String.starts_with ~prefix:"lyn_" t)) tables)); ("files", strs (List.sort compare (project_files ()))) ])

let repo_branch get = ((match get "repo" with "" -> Port_info.components_repo | r -> r), match get "branch" with "" -> "main" | b -> b)

let ui_remote (r : Http.Request.t) =
  let repo, branch = repo_branch (query r) in
  let d = Remote.list ~repo ~branch ~refresh:(query r "refresh" = "1") in
  let installed (it : Json.t) = Json.set it "installed" (Bool (Sys.file_exists (Ui_kit.target App.it.components (Json.get_string it "name")))) in
  let d = Json.set d "items" (Arr (List.map installed (Json.get_array d "items"))) in
  json (Json.set (Json.set d "componentsDir" (Str App.it.components)) "componentsNamespace" (Str (components_ns ())))

let ui_remote_preview r =
  let file = query r "file" in
  if file = "" then error 400 "File parameter is required" else let repo, branch = repo_branch (query r) in json (Remote.preview ~file ~repo ~branch)

let ui_remote_demo r =
  let file = query r "file" and demo = query r "demo" in
  if file = "" || demo = "" then Remote.demo_error 400 "Both file and demo parameters are required"
  else
    try let repo, branch = repo_branch (query r) in Remote.demo ~file ~demo ~repo ~branch
    with Failure m -> Remote.demo_error 500 m

let ui_remote_install r =
  let b = body_json r in
  let file = arg_string b "file" in
  if file = "" then error 400 "Component file is required"
  else
    let repo, branch = repo_branch (arg_string b) in
    let commit =
      match String.lowercase_ascii (arg_string b "commit") with
      | "" -> None
      | c when Remote.is_sha c -> Some c
      | _ -> raise (Answer (error 422 {|"commit" must be a full commit id (40 or 64 hexadecimal digits)|}))
    in
    let path, commit, sha = Remote.install ~file ~repo ~branch ?commit ~force:(arg_bool b "force") App.it.components in
    json (Obj [ ("ok", Bool true); ("path", Str (rel path)); ("namespace", Str (components_ns ())); ("commit", Str commit); ("sha256", Str sha) ])

let ui_add r =
  let b = body_json r in
  match arg_string b "name" with
  | "" -> error 400 "Component name is required"
  | name -> let path = Ui_kit.add ~force:(arg_bool b "force") App.it.components name in json (Obj [ ("ok", Bool true); ("path", Str (rel path)); ("namespace", Str (components_ns ())) ])

(** The table's columns, and which of them hold whole numbers that a browser would round *)
let columns_of_page table =
  List.map
    (function
      | Json.Obj l as c when Http.find (String.uppercase_ascii (Json.get_string c "type")) "INT" 0 <> None ->
          let declared w = Http.find (String.uppercase_ascii (Json.get_string c "type")) w 0 <> None in
          let n = quote_ident (Json.get_string c "name") in
          let past = Printf.sprintf "SELECT EXISTS (SELECT 1 FROM %s WHERE %s > 9007199254740991 OR %s < -9007199254740991)" (quote_ident table) n n in
          Json.Obj (l @ [ ("big", Bool (declared "BIG" || declared "INT8" || Sql.count past [] > 0)) ])
      | c -> c)
    (columns table)

(** The page of a table, for Studio and `lyno make:crud`. The accounts themselves are for administrators, unless somebody says
    "public". *)
let make_crud ?overwrite ?(need_fields = false) b model =
  let fields = arg_string b "fields" in
  (* a database that is still to be made has its tables in the migrations *)
  if (not (connected ())) && Migrator.files () <> [] then ignore (Sql.db ());
  let there = Crud.existing_table (tables ()) model in
  let table = match there with Some t -> t | None -> Crud.table_name model in
  let fields = if fields <> "" then Some (Crud.parse_fields fields) else None in
  if need_fields && there = None && fields = None then failwith (Printf.sprintf "There is no table %s: give its fields, as in name:string price:float" table);
  let access : Crud.access = if arg_bool b "public" then Everybody else if String.lowercase_ascii table = "users" then Admins else if arg_bool b "auth" then Signed_in else Everybody in
  if access = Admins && not (List.mem_assoc "admin" !Auth.roles) then
    failwith {|This page shows the accounts, so it is for the role admin, and lyn.json has no such role: add "roles": { "admin": ["*"] } to it|};
  (access, Crud.generate ~pages:App.it.pages ~table ?columns:(Option.map columns_of_page there) ?fields ~virtual_:(arg_bool b "virtual") ~access ?overwrite ~force:(arg_bool b "force") ())

let ui_crud r =
  let b = body_json r in
  match arg_string b "model" with
  | "" -> error 400 "Model or table name is required"
  | model ->
      let _, g = make_crud b model in
      let left : (string * Json.t) list = if g.left = [] then [] else [ ("leftOut", Arr (List.map (fun (n, why) -> Json.Obj [ ("name", Str n); ("reason", Str why) ]) g.left)) ] in
      json
        (Obj
          ([ ("ok", Json.Bool true); ("path", Str (rel g.path)); ("component", Str g.component); ("table", Str g.table); ("route", Str g.route);
             ("mode", Str (if arg_bool b "virtual" then "VirtualList" else "Paginated DataTable")) ] @ left))

(* a link out of the project (ui/x.lyno -> /somewhere/else.lyno) isn't the project's to give away *)
let inside_root file =
  match (Unix.realpath ".", Unix.realpath file) with
  | root, real -> String.starts_with ~prefix:(root ^ "/") real
  | exception Unix.Unix_error _ -> false

let ui_export r =
  let b = body_json r in
  let file = arg_string b "file" in
  if file = "" || Http.find file ".." 0 <> None || file.[0] = '/' then error 400 "Valid project .lyno or .lml file is required"
  else if not (List.mem file (project_files ()) && Source_file.is file && Sys.file_exists file && inside_root file) then error 404 "Only .lyno and .lml files inside the project can be exported"
  else
    let opt k = match arg_string b k with "" -> None | v -> Some v in
    json (Obj [ ("ok", Bool true); ("bundle", Ui_kit.export ~file ?name:(opt "name") ?version:(opt "version") ?author:(opt "author") ?description:(opt "description") ()) ])

let ui_install r =
  let b = body_json r in
  match arg_string b "bundle" with
  | "" -> error 400 "Paste a .lyn-ui.json bundle to install"
  | text -> let path = Ui_kit.install ~force:(arg_bool b "force") App.it.components text in json (Obj [ ("ok", Bool true); ("path", Str (rel path)); ("namespace", Str (components_ns ())) ])

(* ---- the API ---- *)

let has feature = List.mem feature (Port_info.studio_features ())

let api action (r : Http.Request.t) =
  match action with
  | "overview" -> overview ()
  | "routes" -> routes ()
  | "graph" -> graph ()
  | "services" -> services ()
  | "middlewares" -> middlewares ()
  | "impersonation" -> impersonation ()
  | "impersonation/start" -> mutation r (fun () -> impersonate_start r)
  | "impersonation/stop" -> mutation r impersonate_stop
  (* a secret's whole value: a POST from Studio's own page only, so no other site can read it *)
  | "env/reveal" -> mutation r (fun () -> env_reveal r)
  | "db/tables" -> db_tables r
  | "db/rows" -> db_rows r
  | "db/query" -> mutation r (fun () -> db_query r)
  | "migrations" -> migrations r
  | "migrations/run" -> mutation r (fun () -> migrate r "applied" Migrator.migrate)
  | "migrations/rollback" -> mutation r (fun () -> migrate r "rolledBack" Migrator.rollback)
  | "queue" -> queue ()
  | "queue/work" -> mutation r (fun () -> queue_work r)
  | "queue/retry" -> mutation r (fun () -> queue_retry r)
  | "queue/forget" -> mutation r (fun () -> queue_forget r)
  (* what the app sent to people: only for Studio's own page *)
  | "live" -> studio_call r live
  | "live/send" -> mutation r (fun () -> live_send r)
  | "schedules" -> schedules ()
  | "schedules/run" -> mutation r (fun () -> schedules_run r)
  | "mail" when has "activity.mail" -> studio_call r mail
  | "mail/message" when has "activity.mail" -> studio_call r (fun () -> mail_message r)
  | "mail/clear" when has "activity.mail" -> mutation r mail_clear
  | "cache" -> cache ()
  | "cache/forget" -> mutation r (fun () -> cache_forget r)
  | "cache/flush" -> mutation r (fun () -> Cache.flush_all (); json (Obj [ ("ok", Bool true) ]))
  | "profiler" -> json (Obj [ ("entries", Arr (Profiler.all ())) ])
  | "profiler/clear" -> mutation r (fun () -> Profiler.clear (); json (Obj [ ("ok", Bool true) ]))
  | "ui/catalog" -> ui_catalog ()
  (* these fetch code from GitHub (and the demo runs it): a GET from another site must not reach them *)
  | "ui/remote" -> studio_call r (fun () -> ui_remote r)
  | "ui/remote/preview" -> studio_call r (fun () -> ui_remote_preview r)
  | "ui/remote/demo" -> frame r (fun () -> ui_remote_demo r)
  | "ui/remote/install" -> mutation r (fun () -> ui_remote_install r)
  | "ui/add" -> mutation r (fun () -> ui_add r)
  | "ui/crud" -> mutation r (fun () -> ui_crud r)
  | "ui/export" -> mutation r (fun () -> ui_export r)
  | "ui/install" -> mutation r (fun () -> ui_install r)
  | "diagnostics" -> diagnostics ()
  | _ -> error 404 "Unknown studio endpoint"

(** Whether Studio answers at all: in development, or where the app opened it *)
let on () = Config.env () = "development" || !in_production

let answer (r : Http.Request.t) =
  if unreadable r then error 403 unreadable_error
  else
  match host_error ~env:"LYN_STUDIO_HOSTS" ~guarded:(!guard <> None) ~extra:!hosts ~what:"Lyn Studio" r with
  | Some m -> error 403 m
  | None ->
      (* what a browser says about its own pages: "cross-site", or anything no browser sends, is refused *)
      if not (match fetch_site r with None | Some ("" | "same-origin" | "same-site" | "none") -> true | Some _ -> false) then
        error 403 "Lyn dev tools do not answer requests from other sites. Open the URL directly."
      else if cross_origin r then error 403 "Cross-origin requests to Lyn Studio are not allowed"
      else
        (* only exactly true lets in: Studio runs SQL and signs in as anyone *)
        let who = match !guard with Some g -> (try g r with e -> Log.error "studio guard: %s" (Mask.error e); false) | None -> Local_visitor.is_local r in
        if not who then error 403 (if !guard <> None then "Forbidden" else "Lyn Studio is restricted to localhost unless an explicit guard is configured" ^ Local_visitor.reason r)
        else
          let sub = String.sub r.path (String.length prefix) (String.length r.path - String.length prefix) in
          if sub = "" || sub = "/" then if r.meth = "GET" || r.meth = "HEAD" then page () else error 405 "Method Not Allowed" |> Http.Response.with_header "Allow" "GET, HEAD"
          else if String.starts_with ~prefix:"/api/" sub then (
            (* somebody looks: what Studio keeps of mails and runs is kept for another day *)
            Activity.renew ();
            let act () = api (String.sub sub 5 (String.length sub - 5)) r in
            (* whoever looks changes nothing: the migrations that wait still do *)
            match if r.meth = "GET" || r.meth = "HEAD" then Sql.looking act else act () with
            | a -> a
            | exception Answer a -> a
            | exception e -> error 500 (Mask.text_of e))
          else Http.Response.text ~status:404 "Not Found"

let handle (r : Http.Request.t) =
  let a = answer r in
  (* a live demo's answers, its refusals too, are for a sandboxed frame of their own *)
  if r.path = prefix ^ "/api/ui/remote/demo" && Http.Response.header a "Content-Security-Policy" = None then Remote.demo_headers a else a
