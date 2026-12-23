(** The Admin Console at /_lyn/admin: the same page in every Lyn port (lib/ui/admin.html), and the API it calls.
    docs/studio-api.md in lyn-php is the contract; docs/admin.md says how to use it. *)

let prefix = "/_lyn/admin"
let header = "x-lyn-admin"
let admin_roles = [ "admin"; "super"; "superadmin"; "super_admin"; "owner" ]
let rbac_ability = "admin.rbac"

exception Answer of Http.Response.t

(* ---- answers ---- *)

let json ?(status = 200) (j : Json.t) = Http.Response.json ~status j

(** Its message goes through the one masking function, as Studio's do *)
let error ?(headers = []) status m = List.fold_left (fun a (k, v) -> Http.Response.with_header k v a) (json ~status (Obj [ ("ok", Bool false); ("error", Str (Mask.message m)) ])) headers

(** What the console says of an error. Only the developer reads what it was, also when a guard lets others in; the log has
    it always, and while developing where it came from. *)
let trouble_text what e =
  let trace = Printexc.get_backtrace () in
  Log.error "%s: %s%s" what (Mask.error e) (if Page.development () then "\n" ^ trace else "");
  if Page.developer () then Mask.text_of e else "Internal Server Error"
let trouble e = error 500 (trouble_text "admin" e)

let not_allowed allow = error ~headers:[ ("Allow", allow) ] 405 "Method Not Allowed"

let csp = "default-src 'none'; script-src 'unsafe-inline'; style-src 'unsafe-inline'; img-src 'self' data:; connect-src 'self'; form-action 'self'; base-uri 'none'; frame-ancestors 'none'"

(** What every answer of the console carries *)
let secured (a : Http.Response.t) =
  a
  |> Http.Response.with_header "Cache-Control" "no-store"
  |> Http.Response.with_header "X-Content-Type-Options" "nosniff"
  |> Http.Response.with_header "X-Frame-Options" "DENY"
  |> Http.Response.with_header "Cross-Origin-Resource-Policy" "same-origin"
  |> Http.Response.with_header "Referrer-Policy" "no-referrer"
  |> fun a -> if Http.Response.header a "Content-Security-Policy" = None then Http.Response.with_header "Content-Security-Policy" "frame-ancestors 'none'" a else a

(* ---- the pages ---- *)

(** JSON a script can hold: less-than, greater-than, ampersand, apostrophe and quote as \u003C and so on *)
let script_json (j : Json.t) =
  let s = Json.to_string j in
  let b = Buffer.create (String.length s + 16) in
  String.iter (function '<' -> Buffer.add_string b "\\u003C" | '>' -> Buffer.add_string b "\\u003E" | '&' -> Buffer.add_string b "\\u0026" | '\'' -> Buffer.add_string b "\\u0027" | c -> Buffer.add_char b c) s;
  (* a quote inside a string is escaped already: it becomes \u0022; the ones around strings stay *)
  let s = Buffer.contents b in
  let b = Buffer.create (String.length s) in
  let n = String.length s in
  let rec go i in_str =
    if i < n then
      match s.[i] with
      | '\\' when in_str && i + 1 < n && s.[i + 1] = '"' -> Buffer.add_string b "\\u0022"; go (i + 2) true
      | '\\' when in_str && i + 1 < n -> Buffer.add_char b '\\'; Buffer.add_char b s.[i + 1]; go (i + 2) true
      | '"' -> Buffer.add_char b '"'; go (i + 1) (not in_str)
      | c -> Buffer.add_char b c; go (i + 1) in_str
  in
  go 0 false;
  Buffer.contents b

let fill = Studio.fill

let title () = if App.it.name <> "" && App.it.name <> "app" then App.it.name ^ " Admin" else "Lyn Admin"

let page_vars () = [ ("__BASE_JSON__", script_json (Str prefix)); ("__ADMIN_TITLE__", Html.escape (title ())); ("__ADMIN_PREFIX__", Html.escape prefix) ]

let html ?(status = 200) (r : Http.Request.t) body =
  Http.Response.html ~status (if r.meth = "HEAD" then "" else body) |> Http.Response.with_header "Content-Security-Policy" csp

let studio_url () = if Studio.on () then Json.Str Studio.prefix else Json.Null

(* ---- how the console is reached ---- *)

let env_str k = match Config.get k with Some v when String.trim v <> "" -> Some (String.trim v) | _ -> None
let env_credentials () = env_str "LYN_ADMIN_PASSWORD" <> None || env_str "LYN_ADMIN_PASSWORD_HASH" <> None
let users_table () = Auth.has_table "users"

(** A list from the database, or none of it while that can't be read *)
let or_none f = try f () with _ when Auth.unreadable () -> []

(** The columns of the users table that hold a password's hash *)
let password_column () = let cols = Auth.columns "users" in List.find_opt (fun c -> List.mem c cols) [ "password_hash"; "password"; "hash" ]

(** Signing in is asked for: an authenticator, LYN_ADMIN_PASSWORD, the app's own accounts or a users table. A database that
    can't be read may have one: only "there is no such table" means that there are no accounts. *)
let login_required () = !Admin.authenticator <> None || env_credentials () || !Auth.finder <> None || (try users_table () with _ -> true)
let login_available () = !Admin.authenticator <> None || env_credentials () || (try users_table () && password_column () <> None with _ -> false)
let guarded () = !Admin.guard <> None
let dev_loopback () = (not (guarded ())) && (not (login_required ())) && Page.development ()
let mode () = if dev_loopback () then "dev-loopback" else "guarded"

(** Something besides being at this computer decides who gets in: a guard, an authenticator or LYN_ADMIN_PASSWORD.
    (A users table doesn't: in development, its accounts sign in only here.) *)
let explicit_access () = guarded () || !Admin.authenticator <> None || env_credentials ()

(** Whether Host must name this computer (or an allowed name): unless the app has an access rule of its own, or a
    password on a server. While it is developed a password doesn't change what the check is for: another site's
    page reaching this machine under a name of its own. *)
let host_checked () = (not (guarded () || !Admin.authenticator <> None)) && ((not (env_credentials ())) || Page.development ())

(** In development with nothing else deciding, the console is only for this computer: why a request isn't from it *)
let not_local (r : Http.Request.t) =
  if Page.development () && (not (explicit_access ())) && not (Local_visitor.is_local r) then
    Some (error 403 ("Lyn Admin is restricted to localhost in dev mode unless LYN_ADMIN_PASSWORD, an authenticator or a guard is configured" ^ Local_visitor.reason r))
  else None

(** The developer, at this computer, with nothing else deciding who gets in (in development: LYN_ENV, the one setting
    that says so, isn't production) *)
let developer (r : Http.Request.t) = Page.development () && (not (explicit_access ())) && Local_visitor.is_local r

(** The quick sign-in asks for no password, so it is only for the developer at this computer: in development, when
    nothing else decides who gets in, for a request made here to a name of this computer (a name in LYN_ADMIN_HOSTS
    doesn't count: it may be a tunnel's) *)
let quick_login (r : Http.Request.t) = developer r && Local_visitor.asks_for_this_computer r

(** The developer at a name such as myapp.test: the sign-in page says where the quick sign-in works *)
let open_at_localhost (r : Http.Request.t) = developer r && (not (Local_visitor.asks_for_this_computer r)) && (!Auth.lister <> None || users_table ())

let is_admin_role role = List.mem (String.lowercase_ascii (String.trim role)) admin_roles

(** The calls of the console's own page: X-Lyn-Admin: 1, from this origin *)
let admin_call (r : Http.Request.t) =
  if Http.Request.header r header <> Some "1" then Some (error 403 "Missing X-Lyn-Admin header")
  else if (match Studio.fetch_site r with Some s -> s <> "same-origin" && s <> "none" | None -> false) then Some (error 403 "Cross-site requests to Lyn Admin are not allowed")
  else if Studio.cross_origin r then Some (error 403 "Cross-origin requests to Lyn Admin are not allowed")
  else None

(* ---- the console's own sessions ---- *)

let cookie = "lyn_admin"
let ready = ref false

let tables () =
  Sql.ensure ready "CREATE TABLE IF NOT EXISTS lyn_admin_sessions (hash TEXT PRIMARY KEY, user TEXT NOT NULL, kind TEXT NOT NULL, mark TEXT NOT NULL, created INTEGER NOT NULL, seen INTEGER NOT NULL)"

(** Whether it is there: reading makes none *)
let exist () = Sql.are_there ready [ "lyn_admin_sessions" ]

let now () = int_of_float (Unix.time ())
let idle = 12 * 3600
let longest = 7 * 24 * 3600

type session = { hash : string; who : Json.t; kind : string; mark : string }

(** Sessions that couldn't be written while the database can't be reached: who signs in with LYN_ADMIN_PASSWORD or the
    app's own check needs nothing of it. They end with this program. With when each began and was last seen. *)
let kept : (session * int * int) list ref = ref []
let kept_lock = Mutex.create ()
let keep change = Ctx.locked kept_lock (fun () -> kept := List.filteri (fun i _ -> i < 1000) (change !kept))
let others h = List.filter (fun (s, _, _) -> s.hash <> h)

(** The mark of a quick sign-in's session *)
let quick_mark = "quick"

(** The env account's mark: changing LYN_ADMIN_* signs its sessions out. Salted and slow, as it stands for the password. *)
let env_mark salt =
  let password = Option.value ~default:"" (match env_str "LYN_ADMIN_PASSWORD_HASH" with Some h -> Some h | None -> env_str "LYN_ADMIN_PASSWORD") in
  let user = Option.value ~default:"admin" (match env_str "LYN_ADMIN_EMAIL" with Some u -> Some u | None -> env_str "LYN_ADMIN_USER") in
  salt ^ ":" ^ Crypto.hex_encode (Crypto.pbkdf2_hmac_sha256 ~password:(user ^ "|" ^ password) ~salt ~iterations:20_000 ~dk_len:32)

let env_user () =
  let name = Option.value ~default:"admin" (match env_str "LYN_ADMIN_EMAIL" with Some u -> Some u | None -> env_str "LYN_ADMIN_USER") in
  Json.Obj [ ("id", Str "env-admin"); ("name", Str name); ("email", Str name); ("role", Str "admin") ]

(** A users-table account's mark: its password's hash and its role *)
let table_mark id =
  match password_column () with
  | Some pc when users_table () ->
      Sql.one (Printf.sprintf "SELECT \"%s\" AS h, %s AS role FROM users WHERE CAST(id AS TEXT) = ?" pc (if List.mem "role" (Auth.columns "users") then "role" else "''")) [ `Text id ]
        (fun r -> ((match Sql.cell r "h" with Sqlite.Text h -> h | _ -> ""), (match Sql.cell r "role" with Sqlite.Null -> "" | _ -> Sql.text r "role")))
  | _ -> None

let account_mark kind (who : Json.t) =
  let id = Json.get_string who "id" in
  match kind with
  | "table" -> (
      (* a new password or another role signs the session out; so does the account's end *)
      match table_mark id with Some (h, role) -> Some (String.sub (Crypto.sha256_hex ("lyn-admin|" ^ h ^ "|" ^ role)) 0 32) | None -> Some "")
  | _ -> (match (try Auth.find id with _ when !Admin.authenticator <> None && Auth.unreadable () -> None) with Some u -> Some (String.sub (Crypto.sha256_hex ("lyn-admin|" ^ u.role)) 0 32) | None -> if !Auth.finder = None then None else Some "")

let set_cookie (r : Http.Request.t) ?(age = longest) v =
  let c = Ctx.current () in
  let text = Printf.sprintf "%s=%s; Path=%s; HttpOnly; SameSite=Strict; Max-Age=%d%s" cookie v prefix age (if Http.Request.https r then "; Secure" else "") in
  c.headers <- ("Set-Cookie", text) :: c.headers

let session (r : Http.Request.t) =
  match Http.Request.cookie r cookie with
  | Some t when String.length t >= 20 && String.length t <= 200 -> (
      let h = Crypto.sha256_hex t and n = now () in
      let here = List.find_map (fun (s, created, seen) -> if s.hash = h && seen > n - idle && created > n - longest then Some (s, created) else None) !kept in
      match
        match here with
        | Some (s, _) -> Some s
        | None when not (exist ()) -> None
        | None ->
        Sql.one "SELECT * FROM lyn_admin_sessions WHERE hash = ? AND seen > ? AND created > ?" [ `Text h; `Int (n - idle); `Int (n - longest) ] (fun x ->
            { hash = h; who = (match Json.parse (Sql.text x "user") with Ok j -> j | Error _ -> Null); kind = Sql.text x "kind"; mark = Sql.text x "mark" })
      with
      | None -> None
      | Some s ->
          let current = match s.kind with "env" -> if env_credentials () then Some (env_mark (List.hd (String.split_on_char ':' s.mark))) else Some "" | k -> account_mark k s.who in
          let still =
            if s.mark = quick_mark then quick_login r (* only from this computer, and only while no password is set *)
            else if s.mark = "" then !Admin.authenticator <> None (* an authenticator's; or a quick sign-in from before they were marked *)
            else match current with Some c -> Crypto.constant_time_eq c s.mark | None -> true
          in
          if not still then ((if here <> None then keep (others h) else ignore (Sql.run "DELETE FROM lyn_admin_sessions WHERE hash = ?" [ `Text h ])); None)
          else (
            match here with
            | Some (_, created) -> keep (fun l -> (s, created, n) :: others h l); Some s
            | None -> ignore (Sql.run "UPDATE lyn_admin_sessions SET seen = ? WHERE hash = ?" [ `Int n; `Text h ]);
            Some s))
  | _ -> None

let start_session r ~kind ~mark (who : Json.t) =
  let old = Option.map Crypto.sha256_hex (Http.Request.cookie r cookie) in
  let t = Crypto.random_token () and n = now () in
  Option.iter (fun h -> keep (others h)) old;
  (try
     tables ();
     Option.iter (fun h -> ignore (Sql.run "DELETE FROM lyn_admin_sessions WHERE hash = ?" [ `Text h ])) old;
     ignore (Sql.run "DELETE FROM lyn_admin_sessions WHERE seen < ? OR created < ?" [ `Int (n - idle); `Int (n - longest) ]);
     ignore (Sql.run "INSERT INTO lyn_admin_sessions VALUES (?, ?, ?, ?, ?, ?)" [ `Text (Crypto.sha256_hex t); `Text (Json.to_string who); `Text kind; `Text mark; `Int n; `Int n ])
   with e when Auth.unreadable () ->
     Log.warn "admin: the session of who signed in is kept in memory, since the database can't be read: %s" (Mask.error e);
     keep (fun l -> ({ hash = Crypto.sha256_hex t; who; kind; mark }, n, n) :: l));
  set_cookie r t

let end_session r =
  (* the browser forgets it, also when the table can't be written *)
  set_cookie r ~age:0 "";
  Option.iter (fun t -> keep (others (Crypto.sha256_hex t))) (Http.Request.cookie r cookie);
  match Http.Request.cookie r cookie with Some t when exist () -> ignore (Sql.run "DELETE FROM lyn_admin_sessions WHERE hash = ?" [ `Text (Crypto.sha256_hex t) ]) | _ -> ()

(** The account of a console session, as the app's Auth.user: the env account may do everything *)
let user_of (s : session) : Auth.user option =
  let id = Json.get_string s.who "id" in
  match s.kind with
  | "env" -> Some (Auth.user ~id ~name:(Json.get_string s.who "name") ~email:(Json.get_string s.who "email") ~role:"admin" ~permissions:[ "*" ] ())
  | _ -> (
      match (try Auth.find id with _ when Auth.unreadable () -> None) with
      | Some u -> Some u
      | None -> Some (Auth.user ~id ~name:(Json.get_string s.who "name") ~email:(Json.get_string s.who "email") ~role:(Json.get_string s.who "role") ()))

let summary (u : Auth.user) = Auth.user_json u

(* ---- sign-in limits ---- *)

let lock = Mutex.create ()
let buckets : (string, float * int) Hashtbl.t = Hashtbl.create 64
let known : (string, float) Hashtbl.t = Hashtbl.create 64

(** One more attempt in the bucket: Ok, or Error with the seconds to wait *)
let attempt key most seconds =
  Ctx.locked lock (fun () ->
      let t = Unix.gettimeofday () in
      if Hashtbl.length buckets > 10_000 then Hashtbl.filter_map_inplace (fun _ (until, c) -> if until > t then Some (until, c) else None) buckets;
      match Hashtbl.find_opt buckets key with
      | Some (until, c) when until > t -> if c >= most then Error (max 1 (int_of_float (Float.ceil (until -. t)))) else (Hashtbl.replace buckets key (until, c + 1); Ok ())
      | _ -> Hashtbl.replace buckets key (t +. float_of_int seconds, 1); Ok ())

let clear key = Ctx.locked lock (fun () -> Hashtbl.remove buckets key)
let is_known key = Ctx.locked lock (fun () -> match Hashtbl.find_opt known key with Some until -> until > Unix.gettimeofday () | None -> false)
let remember key = Ctx.locked lock (fun () -> if Hashtbl.length known < 100_000 then Hashtbl.replace known key (Unix.gettimeofday () +. (30. *. 86400.)))

let too_many secs = error ~headers:[ ("Retry-After", string_of_int secs) ] 429 (Printf.sprintf "Too many login attempts. Try again in %ds." secs)

(* ---- sign-in ---- *)

(** The request's JSON object; [None] for an empty body. A body that isn't a JSON object is 400. *)
let body_json (r : Http.Request.t) =
  if String.trim r.body = "" then None
  else match Json.parse r.body with Ok (Obj _ as j) -> Some j | _ -> raise (Answer (error 400 "Send a JSON object"))

let wrong_type k what = Answer (error 422 (Printf.sprintf "%s: has to be %s" k what))

(** A text field (a number is written as one); missing or null is "", a list, an object or a flag is 422 naming it *)
let scalar (j : Json.t) k =
  match Json.get j k with
  | None | Some Null -> ""
  | Some (Str s) -> String.trim s
  | Some (Int i) -> Int64.to_string i
  | Some (Float f) when Float.is_integer f && Float.abs f < 1e15 -> Printf.sprintf "%.0f" f
  | Some (Float f) -> Printf.sprintf "%g" f
  | Some _ -> raise (wrong_type k "a text")

(** A list of texts or numbers, each written as text; missing or null is [] *)
let scalars (j : Json.t) k =
  match Json.get j k with
  | None | Some Null -> []
  | Some (Arr l) -> List.map (function Json.Str s -> s | Int i -> Int64.to_string i | _ -> raise (wrong_type k "a list of texts or numbers")) l
  | Some _ -> raise (wrong_type k "a list")

let api_login (r : Http.Request.t) =
  if r.meth <> "POST" then not_allowed "POST"
  else
    let address = Guard.network (Http.Request.ip r) in
    match attempt ("addr:" ^ address) 10 60 with
    | Error secs -> too_many secs
    | Ok () -> (
        let body = Option.value ~default:(Obj []) (body_json r) in
        let identity = match scalar body "email" with "" -> scalar body "username" | e -> e in
        let password = match Json.get body "password" with Some (Str s) -> s | None | Some Null -> "" | Some _ -> raise (wrong_type "password" "a text") in
        if identity = "" || password = "" then error 422 "Email/username and password are required."
        else
          let account = Crypto.sha256_hex (String.lowercase_ascii identity) in
          let known_key = account ^ ":" ^ address in
          match if is_known known_key then Ok () else attempt ("account:" ^ account) 20 300 with
          | Error secs -> too_many secs
          | Ok () -> (
              let found : (Json.t * string * string * Auth.user option) option =
                (* (who, kind, mark, the app's account to sign in) *)
                match !Admin.authenticator with
                | Some f -> (
                    match f ~email:identity ~password with
                    | Some u -> Some (summary u, "app", Option.value ~default:"" (account_mark "app" (summary u)), Some u)
                    | None -> None)
                | None when env_credentials () ->
                    let name = Option.value ~default:"admin" (match env_str "LYN_ADMIN_EMAIL" with Some u -> Some u | None -> env_str "LYN_ADMIN_USER") in
                    let user_ok = Crypto.constant_time_eq (String.lowercase_ascii name) (String.lowercase_ascii identity) in
                    (* the hash when there is one, else the password (env_credentials says one of them is there) *)
                    let pass_ok =
                      match env_str "LYN_ADMIN_PASSWORD_HASH" with
                      | Some h -> Crypto.verify_password password h
                      | None -> Crypto.constant_time_eq (Crypto.sha256_hex (Option.value ~default:"" (env_str "LYN_ADMIN_PASSWORD"))) (Crypto.sha256_hex password)
                    in
                    if user_ok && pass_ok then Some (env_user (), "env", env_mark (Crypto.random_hex 8), None) else None
                | None when users_table () && password_column () <> None ->
                    let pc = Option.get (password_column ()) in
                    let cols = Auth.columns "users" in
                    let row by v = Sql.one (Printf.sprintf "SELECT CAST(id AS TEXT) AS id, \"%s\" AS h FROM users WHERE \"%s\" = ?" pc by) [ `Text v ] (fun x -> (Sql.text x "id", match Sql.cell x "h" with Sqlite.Text s -> Some s | _ -> None)) in
                    let found =
                      match if List.mem "email" cols then (match row "email" (String.lowercase_ascii identity) with Some x -> Some x | None -> row "email" identity) else None with
                      | Some x -> Some x
                      | None -> if List.mem "username" cols then row "username" identity else None
                    in
                    let hash = Option.bind found snd in
                    if Auth.check password hash then
                      let id = fst (Option.get found) in
                      let acc = List.find_opt (fun (u : Auth.user) -> u.id = id) (Auth.table_accounts 100_000) in
                      Option.map
                        (fun (u : Auth.user) -> (summary u, "table", Option.value ~default:"" (account_mark "table" (summary u)), Auth.find id))
                        (match Auth.find id with Some u -> Some u | None -> acc)
                    else None
                | None -> raise (Answer (error 400 "No sign-in is set up for the Admin Console. Set LYN_ADMIN_PASSWORD in .env, add a users table with a password_hash column, or give Admin.authenticate."))
              in
              match found with
              | None -> error 401 "Invalid email/username or password."
              | Some (who, kind, mark, app_user) ->
                  let role = Json.get_string who "role" in
                  (* with the users table alone, any of the app's users would do: ask for an administrator's role *)
                  if kind = "table" && !Admin.authenticator = None && (not (env_credentials ())) && not (is_admin_role role) then
                    error 403 (Printf.sprintf "This account isn't an administrator's (a `role` of %s). To let others in, give Admin.authenticate." (String.concat ", " admin_roles))
                  else (
                    start_session r ~kind ~mark who;
                    (match app_user with Some u when Request.Slot.get () <> None -> (try Auth.login u with _ -> ()) | _ -> ());
                    clear ("account:" ^ account);
                    remember known_key;
                    json (Obj [ ("ok", Bool true); ("user", who) ]))))

let api_logout (r : Http.Request.t) =
  if r.meth <> "POST" then not_allowed "POST"
  else (
    end_session r;
    Auth.logout ();
    json (Obj [ ("ok", Bool true) ]))

let dev_accounts (r : Http.Request.t) =
  if not (quick_login r) then []
  else List.filter (fun (u : Auth.user) -> is_admin_role u.role) (Auth.all_accounts 50)

let api_dev_login (r : Http.Request.t) =
  if r.meth <> "POST" then not_allowed "POST"
  else if not (quick_login r) then error 403 "Quick admin picker is only available on localhost in development"
  else
    let id = match body_json r with Some b -> scalar b "id" | None -> "" in
    if id = "" then error 422 "Specify an admin account id"
    else
      match List.find_opt (fun (u : Auth.user) -> u.id = id) (dev_accounts r) with
      | None -> error 403 "Admin account not found or does not have an admin role"
      | Some u ->
          (* the console's session only, marked: not the app's own, which would outlive the rule (a password set later
             wouldn't end it) *)
          start_session r ~kind:"app" ~mark:quick_mark (summary u);
          json (Obj [ ("ok", Bool true); ("user", summary u) ])

let login_page (r : Http.Request.t) =
  let accounts = List.map (fun (u : Auth.user) -> Json.Obj [ ("id", Str u.id); ("name", Str u.name); ("email", Str u.email); ("role", Str u.role) ]) (dev_accounts r) in
  let login = Json.Obj ([ ("studioUrl", studio_url ()); ("devAccounts", Arr accounts) ] @ if open_at_localhost r then [ ("openAtLocalhost", Bool true) ] else []) in
  html r (fill Shared_ui.admin_login (page_vars () @ [ ("__LOGIN_JSON__", script_json login) ]))

let forbidden_page (r : Http.Request.t) reason = html ~status:403 r (fill Shared_ui.admin_forbidden (page_vars () @ [ ("__REASON__", Html.escape reason) ]))

(* ---- access ---- *)

(** Who is using the console: its own session's account, or the app's signed-in user *)
let who () = Auth.shown ~missing:None Auth.current

let is_administrator (u : Auth.user) = is_admin_role u.role || Auth.may u "*" || Auth.may u "admin"

(** Whether the user may use at least one panel, or the Access Control tab *)
let has_any (u : Auth.user) = is_administrator u || Auth.may u rbac_ability || List.exists (fun p -> Admin.passes p) !Admin.panels

let wants_json (r : Http.Request.t) = match Http.Request.header r "accept" with Some a -> Http.find a "application/json" 0 <> None | None -> false

let unread = "Who may get in can't be read, because the database doesn't answer. The Admin Console stays closed until it does. What went wrong is in the server's log."

(** The accounts can't be read: closed for everybody, the developer too. What the driver said is for the log. *)
let closed (r : Http.Request.t) ~api e =
  Log.now_and_then "admin" (Printf.sprintf "admin: who may get in can't be read: %s" (Mask.error e));
  if api || wants_json r then error 503 unread else forbidden_page r unread

(** Whether only accounts of the database could let somebody in, and it can't be read: with what it said *)
let accounts_unread () = if explicit_access () then None else match users_table () with true | false -> None | exception e -> Some e

let access_error (r : Http.Request.t) ~api =
  match !Admin.guard with
  | Some g -> (
      match g r with
      | true -> None
      | false -> Some (if api then error 403 "Forbidden" else forbidden_page r "Your request was rejected by the configured admin guard.")
      | exception e ->
          Log.error "admin guard: %s" (Mask.error e);
          Some (if Auth.unreadable () then closed r ~api e else if api then error 403 "Forbidden" else forbidden_page r "Your request was rejected by the configured admin guard."))
  | None ->
      if login_required () then
        match who () with
        | exception e -> Some (closed r ~api e)
        | None when accounts_unread () <> None -> Option.map (closed r ~api) (accounts_unread ())
        | None -> Some (if api || wants_json r then error 401 "Unauthenticated" else login_page r)
        | Some u -> if has_any u then None else Some (if api then error 403 "Forbidden" else forbidden_page r "The signed-in account has no admin panel it may use.")
      else if Page.development () then not_local r
      else Some (error 403 "Forbidden")

(* ---- the schema ---- *)

let humanize s =
  let b = Buffer.create (String.length s) in
  String.iteri (fun i c -> if c = '_' || c = '-' || c = '.' then Buffer.add_char b ' ' else (if i > 0 && c >= 'A' && c <= 'Z' && s.[i - 1] >= 'a' && s.[i - 1] <= 'z' then Buffer.add_char b ' '; Buffer.add_char b c)) s;
  String.capitalize_ascii (String.lowercase_ascii (String.trim (Buffer.contents b)))

let slugify s =
  let b = Buffer.create (String.length s) in
  String.iter (fun c -> match Char.lowercase_ascii c with ('a' .. 'z' | '0' .. '9') as c -> Buffer.add_char b c | _ -> if Buffer.length b > 0 && Buffer.nth b (Buffer.length b - 1) <> '-' then Buffer.add_char b '-') s;
  let s = Buffer.contents b in
  let s = if s <> "" && s.[String.length s - 1] = '-' then String.sub s 0 (String.length s - 1) else s in
  if s = "" then "general" else s

let value_type t =
  let t = String.trim t in
  let t = if String.ends_with ~suffix:" option" t then String.sub t 0 (String.length t - 7) else t in
  match t with "int" -> "int" | "float" -> "float" | "bool" -> "bool" | "string" -> "string" | t when String.ends_with ~suffix:" list" t || String.ends_with ~suffix:" array" t -> "array" | _ -> "mixed"

let contains s sub = Http.find s sub 0 <> None

let input_of name vt =
  match vt with
  | "bool" -> "checkbox"
  | "int" | "float" -> "number"
  | "array" -> "json"
  | _ ->
      let l = String.lowercase_ascii name in
      if List.exists (contains l) [ "password"; "passwd"; "secret"; "token" ] then "password"
      else if contains l "email" then "email"
      else if l = "date" || String.ends_with ~suffix:"_date" l then "date"
      else if l = "url" || String.ends_with ~suffix:"_url" l || List.exists (contains l) [ "website"; "endpoint"; "webhook" ] then "url"
      else if List.exists (contains l) [ "body"; "content"; "description"; "notes"; "bio"; "message"; "reason"; "sql"; "json"; "payload"; "markdown"; "html"; "csv" ] then "textarea"
      else "text"

let attributes (p : Admin.panel) =
  (if p.discovery = "attribute" then [ "[@admin]" ] else [])
  @ List.filter_map (function Guard.Auth -> Some "[@auth]" | Permission x -> Some (Printf.sprintf "[@permission %S]" x) | Role x -> Some (Printf.sprintf "[@role %S]" x) | Rate (n, s) -> Some (Printf.sprintf "[@rate_limit %d, %d]" n s) | Public -> Some "[@public]") p.guards

let item_json ~slugs (p : Admin.panel) : Json.t =
  let params =
    List.map
      (fun (x : Admin.param) ->
        let vt = value_type x.ptype in
        let input = if p.view = "import" && x.pname = "csv" then "textarea" else input_of x.pname vt in
        Json.Obj
          [ ("name", Str x.pname); ("label", Str (humanize x.pname)); ("valueType", Str vt); ("input", Str input); ("source", Str "arg"); ("required", Bool x.required);
            ("nullable", Bool (not x.required)); ("default", if vt = "bool" then Bool false else Null); ("placeholder", Str ""); ("help", Str ""); ("options", Arr []); ("min", Null); ("max", Null);
            ("step", match vt with "int" -> Str "1" | "float" -> Str "any" | _ -> Null); ("rows", Json.int 3) ])
      p.params
  in
  let required = List.exists (fun (x : Admin.param) -> x.required) p.params in
  let auto = (match p.view with "table" | "stats" | "chart" | "log" | "detail" -> true | _ -> false) && not required in
  let ability = List.find_map (function Guard.Permission x -> Some x | _ -> None) p.guards in
  Obj
    [ ("id", Str p.id); ("kind", Str "admin_rpc"); ("group", Str p.group); ("groupSlug", Str (Option.value ~default:(slugify p.group) (List.assoc_opt (String.lowercase_ascii p.group) slugs))); ("groupOrder", Null); ("type", Str p.view); ("title", Str p.title);
      ("description", Str p.description); ("icon", Str p.icon); ("order", Json.int p.order); ("ability", match ability with Some a -> Str a | None -> Null);
      ("method", Str "POST"); ("path", Null); ("fn", Str p.fn); ("placeholders", Arr []); ("hasUpload", Bool false); ("params", Arr params);
      ("columns", Arr (List.map (fun c -> Json.Str c) p.columns)); ("attributes", Arr (List.map (fun a -> Json.Str a) (attributes p))); ("source", Str p.source);
      ("confirm", if p.confirm = "" then Null else Str p.confirm); ("danger", Bool false); ("autoLoad", Bool auto);
      ( "submitLabel",
        Str (match p.view with "table" | "log" -> "Load" | "stats" | "chart" | "detail" -> "Fetch" | "form" -> "Submit" | "action" -> "Run Action" | "import" -> "Import CSV" | _ -> "Execute") );
      ("discovery", Str p.discovery) ]

(** The panels this request may see: all of them on localhost without sign-in (each runs its own guards), else the ones the
    user passes *)
let visible () = if who () = None && not (guarded ()) then !Admin.panels else List.filter Admin.passes !Admin.panels

let groups_json (items : Admin.panel list) =
  let seen = ref [] in
  List.iter
    (fun (p : Admin.panel) ->
      let key = String.lowercase_ascii p.group in
      match List.assoc_opt key !seen with
      | Some (name, order, count, types) -> seen := (key, (name, order, count + 1, p.view :: types)) :: List.remove_assoc key !seen
      | None -> seen := !seen @ [ (key, (p.group, p.order, 1, [ p.view ])) ])
    items;
  let l =
    List.map
      (fun (key, (name, order, count, types)) ->
        let info = List.assoc_opt key !Admin.groups_info in
        let name = match info with Some i -> i.gname | None -> name in
        let order = match info with Some { gorder = Some o; _ } -> o | _ -> order in
        let counted = List.fold_left (fun acc t -> match List.assoc_opt t acc with Some n -> (t, n + 1) :: List.remove_assoc t acc | None -> acc @ [ (t, 1) ]) [] (List.rev types) in
        ( (order, String.lowercase_ascii name),
          (key, name, fun slug ->
            Json.Obj
              [ ("name", Str name); ("slug", Str slug); ("icon", Str (match info with Some i -> i.gicon | None -> "")); ("order", Json.int order);
                ("description", Str (match info with Some i -> i.gdescription | None -> "")); ("count", Json.int count); ("types", Obj (List.map (fun (t, n) -> (t, Json.int n)) counted)) ]) ))
      !seen
  in
  (* two groups never share a tab, and none takes the place of the console's own: "R&D" and "R D", or two names
     without a Latin letter, come to the same slug *)
  let taken = ref [ "overview"; "rbac"; "docs" ] in
  List.map
    (fun (_, (key, name, group)) ->
      let base = slugify name in
      let rec free n = let s = if n = 1 then base else Printf.sprintf "%s-%d" base n in if List.mem s !taken then free (n + 1) else s in
      let slug = free 1 in
      taken := slug :: !taken;
      (key, slug, group slug))
    (List.sort (fun (a, _) (b, _) -> compare a b) l)

(* ---- permissions: what the app names, where ---- *)

let studio_permissions () : (string * Json.t list) list =
  match Studio.data () with
  | Obj _ as d -> List.filter_map (fun p -> match Json.get p "key" with Some (Str k) -> Some (k, Json.get_array p "sources") | _ -> None) (Json.get_array d "permissions")
  | _ -> []

let permissions_catalog () : Json.t list =
  let found : (string * Json.t list) list ref = ref [] in
  let add key src =
    if key <> "" && key <> "*" then
      match List.assoc_opt key !found with
      | Some l -> if not (List.mem src l) then found := (key, l @ [ src ]) :: List.remove_assoc key !found
      | None -> found := (key, [ src ]) :: !found
  in
  let from_studio = studio_permissions () in
  List.iter (fun (k, l) -> List.iter (add k) l) from_studio;
  if from_studio = [] then (
    let attr tag = Json.Obj [ ("kind", Str "component_attr"); ("tag", Str tag) ] in
    List.iter (fun (x : Page.route) -> List.iter (function Guard.Permission p -> add p (attr ("[@permission] " ^ x.name)) | _ -> ()) x.guards) !Page.routes;
    Hashtbl.iter (fun name (f : Rpc.fn) -> List.iter (function Guard.Permission p -> add p (attr ("[@permission] " ^ name)) | _ -> ()) f.guards) Rpc.all;
    List.iter (fun (p : Admin.panel) -> List.iter (function Guard.Permission x -> add x (attr ("[@permission] " ^ p.fn)) | _ -> ()) p.guards) !Admin.panels;
    List.iter (fun (role, ps) -> List.iter (fun p -> add p (Json.Obj [ ("kind", Str "lyn.json"); ("tag", Str ("role " ^ role)); ("file", Str "lyn.json") ])) ps) !Auth.roles);
  add rbac_ability (Json.Obj [ ("kind", Str "custom"); ("tag", Str "Admin Console: Access Control") ]);
  let custom = Rbac.custom_permissions () in
  List.iter (fun (k, _, _, _) -> if not (List.mem_assoc k !found) then found := (k, []) :: !found) custom;
  let keys = List.sort compare (List.map fst !found) in
  List.map
    (fun k ->
      let c = List.find_opt (fun (x, _, _, _) -> x = k) custom in
      let label, category, description = match c with Some (_, l, c, d) -> ((if l = "" then Rbac.humanize k else l), (if c = "" then Rbac.category_of k else c), d) | None -> (Rbac.humanize k, Rbac.category_of k, "") in
      let sources = List.assoc k !found @ match c with Some _ -> [ Json.Obj [ ("kind", Str "custom") ] ] | None -> [] in
      Json.Obj
        [ ("key", Str k); ("label", Str label); ("category", Str category); ("description", Str description); ("isCustom", Bool (c <> None)); ("sources", Arr sources) ])
    keys

let db_available () = Sql.path () <> ""

let schema (r : Http.Request.t) =
  ignore r;
  let items = visible () in
  let by_type = List.fold_left (fun acc (p : Admin.panel) -> match List.assoc_opt p.view acc with Some n -> (p.view, n + 1) :: List.remove_assoc p.view acc | None -> acc @ [ (p.view, 1) ]) [] items in
  let found = groups_json items in
  let groups = List.map (fun (_, _, g) -> g) found and slugs = List.map (fun (k, s, _) -> (k, s)) found in
  let user = match who () with Some u -> summary u | None -> Null in
  let count_roles = List.length (or_none Rbac.roles) and count_groups = List.length (or_none Rbac.groups) in
  json
    (Obj
       [ ("ok", Bool true); ("title", Str (title ())); ("prefix", Str prefix); ("rpcPath", Str "/_lyn/rpc"); ("studioUrl", studio_url ());
         ("framework", Port_info.framework ());
         ("features", Arr (List.map (fun s -> Json.Str s) Port_info.admin_features)); ("text", Port_info.admin_text ()); ("mode", Str (mode ())); ("loggedIn", Bool (who () <> None));
         ("loginAvailable", Bool (login_available ())); ("user", user);
         ("rbacSummary", Obj [ ("permissions", Json.int (List.length (or_none permissions_catalog))); ("roles", Json.int count_roles); ("groups", Json.int count_groups) ]);
         ( "counts",
           Obj
             [ ("total", Json.int (List.length items)); ("groups", Json.int (List.length groups)); ("endpoints", Json.int 0); ("rpcs", Json.int 0); ("adminRpcs", Json.int (List.length items));
               ("byType", Obj (List.map (fun (t, n) -> (t, Json.int n)) by_type)) ] );
         ("groups", Arr groups); ("items", Arr (List.map (item_json ~slugs) items)) ])

(* ---- running a panel ---- *)

let arg_text (j : Json.t) = match j with Str s -> Some s | Int i -> Some (Int64.to_string i) | Float f -> Some (Printf.sprintf "%.17g" f) | Bool b -> Some (string_of_bool b) | Null -> None | j -> Some (Json.to_string j)

(** "field: message", as Validate.need and refuse "..." give it, into the page's errors *)
let field_errors m =
  match String.index_opt m ':' with
  | Some i when i > 0 && i < 60 && not (String.contains (String.sub m 0 i) ' ' && String.length (String.sub m 0 i) > 30) ->
      Json.Obj [ (String.trim (String.sub m 0 i), Arr [ Str (String.trim (String.sub m (i + 1) (String.length m - i - 1))) ]) ]
  | _ -> Obj []

let invoke (r : Http.Request.t) =
  if r.meth <> "POST" then not_allowed "POST"
  else
    match body_json r with
    | None -> error 400 "Specify an admin item id"
    | Some body -> (
        let id = scalar body "id" in
        if id = "" then error 400 "Specify an admin item id"
        else
          match List.find_opt (fun (p : Admin.panel) -> p.id = id) !Admin.panels with
          | None -> error 404 (Printf.sprintf "Unknown admin action '%s'" id)
          | Some p -> (
              if (who () <> None || guarded ()) && not (Admin.passes p) then error 403 "Forbidden"
              else
                let args = match Json.get body "args" with Some (Obj l) -> l | None | Some Null -> [] | Some _ -> raise (wrong_type "args" "an object") in
                let query = List.filter_map (fun (k, v) -> if List.exists (fun (x : Admin.param) -> x.pname = k) p.params || p.discovery = "registered" then Option.map (fun s -> (k, s)) (arg_text v) else None) args in
                let query = List.filter (fun (_, v) -> v <> "") query in
                let t0 = Unix.gettimeofday () in
                let ms () = Float.round ((Unix.gettimeofday () -. t0) *. 100000.) /. 100. in
                let fail status m extra = let m = Mask.message m in json ~status (Json.Obj ([ ("ok", Json.Bool false); ("status", Json.int status); ("error", Json.Str m) ] @ extra @ [ ("durationMs", Json.Float (ms ())) ])) in
                let missing = List.filter (fun (x : Admin.param) -> x.required && not (List.mem_assoc x.pname query)) p.params in
                match Guard.check p.fn p.guards with
                | exception Fail.Denied (st, m) -> fail st m []
                | () ->
                if missing <> [] then
                  fail 422 (Printf.sprintf "%s: is required" (humanize (List.hd missing).pname))
                    [ ("errors", Json.Obj (List.map (fun (x : Admin.param) -> (x.pname, Json.Arr [ Json.Str "is required" ])) missing)) ]
                else
                match p.run { r with params = []; query } with
                | v -> json (Obj [ ("ok", Bool true); ("status", Json.int 200); ("result", Admin.to_json v); ("durationMs", Float (ms ())) ])
                | exception Fail.Refused m -> fail 422 m [ ("errors", field_errors (Mask.message m)) ]
                | exception Fail.Not_found_page -> fail 422 "A field is missing, or isn't the value it should be" [ ("errors", Obj []) ]
                | exception Fail.Denied (s, m) -> fail s m []
                | exception e ->
                    fail 500 (trouble_text ("admin " ^ p.fn) e) []))

(* ---- Access Control ---- *)

(** Who may change every role and group, rather than only hand out what they hold *)
let unlimited () =
  match who () with
  | Some u -> is_administrator u
  | None -> (not (Auth.missing ())) && (dev_loopback () || guarded ())

let may_use_rbac () = unlimited () || Auth.allowed rbac_ability

let grantable perms =
  if not (unlimited ()) then
    let held = Option.fold ~none:[] ~some:Auth.permissions_of (who ()) in
    List.iter (fun p -> if p <> "" && not (List.exists (fun g -> Auth.covers g p) held) then raise (Answer (error 403 (Printf.sprintf "This needs the '%s' permission, which your account doesn't have." p)))) perms

let strs (j : Json.t) k = List.filter_map (function Json.Str s -> Some s | Int i -> Some (Int64.to_string i) | _ -> None) (Json.get_array j k)

(** A positive whole number, or one written as text *)
let positive k = function
  | Json.Int i when i > 0L && i < 1_000_000_000_000L -> Int64.to_int i
  | Str s when String.length s < 13 && s <> "" && String.for_all (fun c -> c >= '0' && c <= '9') s && int_of_string s > 0 -> int_of_string s
  | _ -> raise (wrong_type k "a positive whole number")

let ints (j : Json.t) k =
  match Json.get j k with
  | None | Some Null -> []
  | Some (Arr l) -> List.map (positive k) l
  | Some _ -> raise (wrong_type k "a list of ids")

(** The body's id: missing, null or "" is [None] *)
let id_of (j : Json.t) = match Json.get j "id" with None | Some Null | Some (Str "") -> None | Some v -> Some (positive "id" v)

(** A DELETE's id: the body's, or the query's when there is no body *)
let delete_id (r : Http.Request.t) =
  match body_json r with
  | Some b -> id_of b
  | None -> ( match List.assoc_opt "id" r.query with None | Some "" -> None | Some s -> Some (positive "id" (Str s)))
let role_perms id = match Rbac.role id with Some j -> strs j "permissions" | None -> []
let group_perms id = match Rbac.group id with Some j -> strs j "effectivePermissions" | None -> []

let rbac_users () = List.map (fun (u : Auth.user) -> Json.Obj [ ("id", Str u.id); ("name", Str (if u.name = "" then (if u.email = "" then "#" ^ u.id else u.email) else u.name)); ("email", Str u.email); ("role", Str u.role) ]) (Auth.all_accounts 200)

let rbac_state (r : Http.Request.t) =
  if r.meth <> "GET" then not_allowed "GET"
  else (
    json
      (Obj
         [ ("ok", Bool true); ("dbAvailable", Bool (db_available ())); ("permissions", Arr (permissions_catalog ())); ("roles", Arr (Rbac.roles ())); ("groups", Arr (Rbac.groups ()));
           ("users", Arr (rbac_users ())) ]))

let need_body r = match body_json r with Some b -> b | None -> raise (Answer (error 400 "JSON payload required"))

let rbac_permissions (r : Http.Request.t) =
  match r.meth with
  | "POST" ->
      let b = need_body r in
      let key = scalar b "key" in
      grantable [ key ];
      let p = Rbac.save_permission ~key ~label:(scalar b "label") ~category:(scalar b "category") ~description:(scalar b "description") in
      json (Obj [ ("ok", Bool true); ("permission", p) ])
  | "DELETE" ->
      let key = match body_json r with Some b -> scalar b "key" | None -> String.trim (Option.value ~default:"" (List.assoc_opt "key" r.query)) in
      if key = "" then error 400 "Permission key is required"
      else (
        grantable [ key ];
        json (Obj [ ("ok", Bool true); ("deleted", Bool (Rbac.delete_permission key)) ]))
  | _ -> not_allowed "POST, DELETE"

let rbac_roles (r : Http.Request.t) =
  match r.meth with
  | "POST" ->
      let b = need_body r in
      let id = id_of b in
      let perms = scalars b "permissions" in
      grantable (perms @ match id with Some i -> role_perms i | None -> []);
      let slug = match scalar b "slug" with "" -> None | s -> Some s in
      json (Obj [ ("ok", Bool true); ("role", Rbac.save_role ?id ~name:(scalar b "name") ?slug ~description:(scalar b "description") perms) ])
  | "DELETE" -> (
      let id = delete_id r in
      match id with
      | None -> error 400 "Role id is required"
      | Some i -> grantable (role_perms i); json (Obj [ ("ok", Bool true); ("deleted", Bool (Rbac.delete_role i)) ]))
  | _ -> not_allowed "POST, DELETE"

let rbac_groups (r : Http.Request.t) =
  match r.meth with
  | "POST" ->
      let b = need_body r in
      let id = id_of b in
      let role_ids = ints b "roleIds" in
      grantable (List.concat_map role_perms role_ids @ match id with Some i -> group_perms i | None -> []);
      let slug = match scalar b "slug" with "" -> None | s -> Some s in
      json (Obj [ ("ok", Bool true); ("group", Rbac.save_group ?id ~name:(scalar b "name") ?slug ~description:(scalar b "description") role_ids (scalars b "memberIds")) ])
  | "DELETE" -> (
      let id = delete_id r in
      match id with
      | None -> error 400 "User group id is required"
      | Some i -> grantable (group_perms i); json (Obj [ ("ok", Bool true); ("deleted", Bool (Rbac.delete_group i)) ]))
  | _ -> not_allowed "POST, DELETE"

let rbac_inspect (r : Http.Request.t) =
  if r.meth <> "GET" then not_allowed "GET"
  else
    let uid = String.trim (Option.value ~default:"" (List.assoc_opt "userId" r.query)) in
    if uid = "" then error 400 "Specify userId"
    else
      let u =
        match Auth.find uid with
        | Some u -> u
        | None -> ( match List.find_opt (fun (u : Auth.user) -> u.id = uid) (Auth.all_accounts 100_000) with Some u -> u | None -> raise (Answer (error 404 ("No user has the id " ^ uid))))
      in
      let sources = Rbac.roles_of ~id:u.id ~role:u.role in
      let ids = List.sort_uniq compare (List.map fst sources) in
      let roles =
        List.filter_map
          (fun rid ->
            Option.map
              (fun j ->
                let how = List.sort_uniq compare (List.filter_map (fun (x, s) -> if x = rid then Some (if s = "user role" then "user.role (" ^ String.lowercase_ascii u.role ^ ")" else s) else None) sources) in
                Json.Obj [ ("id", Json.int rid); ("slug", Str (Json.get_string j "slug")); ("name", Str (Json.get_string j "name")); ("sources", Arr (List.map (fun s -> Json.Str s) how)); ("permissions", Option.value ~default:(Json.Arr []) (Json.get j "permissions")) ])
              (Rbac.role rid))
          ids
      in
      let perms = List.sort_uniq compare (Auth.permissions_of u) in
      let check = String.trim (Option.value ~default:"" (List.assoc_opt "check" r.query)) in
      json
        (Obj
           ([ ("ok", Json.Bool true); ("user", summary u); ("groups", Json.Arr (Rbac.groups_of u.id)); ("roles", Json.Arr roles); ("permissions", Json.Arr (List.map (fun p -> Json.Str p) perms)) ]
           @ if check = "" then [] else [ ("check", Obj [ ("key", Str check); ("allowed", Bool (Auth.may u check)) ]) ]))

let api action (r : Http.Request.t) =
  let rbac f = if not (may_use_rbac ()) then error 403 (Printf.sprintf "Access Control is for administrators and accounts with the '%s' permission." rbac_ability) else f r in
  try
    match action with
    | "schema" -> if r.meth = "GET" || r.meth = "HEAD" then schema r else not_allowed "GET"
    | "invoke" -> invoke r
    | "docs" -> if r.meth = "GET" then json (Obj (("ok", Bool true) :: Port_info.admin_docs ())) else not_allowed "GET"
    | "rbac" -> rbac rbac_state
    | "rbac/permissions" -> rbac rbac_permissions
    | "rbac/roles" -> rbac rbac_roles
    | "rbac/groups" -> rbac rbac_groups
    | "rbac/inspect" -> rbac rbac_inspect
    | _ -> error 404 "Unknown admin API endpoint"
  with
  | Answer a -> a
  | Invalid_argument m -> error 422 m
  | e -> trouble e

(** Signs the console's own session in for this request, so panels' guards see its account *)
let adopt (r : Http.Request.t) =
  (* (somebody a guard lets in may have an old session here too: that it can't be read changes nothing for them) *)
  match (try session r with _ when Auth.unreadable () -> None) with
  | Some s -> ( match user_of s with Some u when (match who () with Some c -> c.id <> u.id | None -> true) -> Auth.Slot.set (Some u) | _ -> ())
  | None -> ()

let answer (r : Http.Request.t) =
  let sub = String.sub r.path (String.length prefix) (String.length r.path - String.length prefix) in
  let api_call = String.starts_with ~prefix:"/api/" sub in
  if Studio.unreadable r then error 403 Studio.unreadable_error
  else
    match Studio.refused_host ~env:"LYN_ADMIN_HOSTS" ~guarded:(not (host_checked ())) ~extra:!Admin.hosts r with
    | Some shown -> error 403 (Printf.sprintf "Lyn Admin does not answer to Host '%s'. Add LYN_ADMIN_HOSTS=%s to .env, or pass it to Admin.allow_hosts." shown shown)
    | None -> (
        match not_local r with
        | Some e -> e
        | None ->
            if sub = "/login" && accounts_unread () <> None then closed r ~api:false (Option.get (accounts_unread ()))
            else if sub = "/login" then if r.meth = "GET" || r.meth = "HEAD" then login_page r else not_allowed "GET, HEAD"
            else if sub = "/api/login" || sub = "/api/logout" || sub = "/api/dev-login" then
              match admin_call r with
              | Some e -> e
              | None -> (
                  try match sub with "/api/login" -> api_login r | "/api/dev-login" -> api_dev_login r | _ -> api_logout r
                  with e when (match e with Answer _ -> false | _ -> Auth.unreadable ()) -> closed r ~api:true e)
            else (
              adopt r;
              match access_error r ~api:api_call with
              | Some e -> e
              | None ->
                  if sub = "" || sub = "/" then if r.meth = "GET" || r.meth = "HEAD" then html r (fill Shared_ui.admin (page_vars ())) else not_allowed "GET, HEAD"
                  else if api_call then match admin_call r with Some e -> e | None -> api (String.sub sub 5 (String.length sub - 5)) r
                  else Http.Response.text ~status:404 "Not Found"))

(** Whether somebody has to sign in, and who has, are questions to the database: when it doesn't answer, nobody is let in *)
let handle r = secured (match answer r with a -> a | exception Answer a -> a | exception e -> trouble e)
