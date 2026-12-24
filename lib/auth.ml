(** Who is there. The app says how a user is found; sessions are kept in the database, and the user is looked up again
    for every request, so one who was removed or got another role is so at once. *)

type user = { id : string; name : string; email : string; role : string; permissions : string list (* besides the role's *) }

let user ~id ~name ?(email = "") ~role ?(permissions = []) () = { id; name; email; role; permissions }

let roles : (string * string list) list ref = ref []
let finder : (string -> user option) option ref = ref None

(** How the app finds a user by id *)
let users f = finder := Some f

let cookie = "lyn_session"
let idle = 12 * 3600
let longest = 7 * 24 * 3600

let ready = ref false
let tables () =
  Sql.ensure ready
    "CREATE TABLE IF NOT EXISTS lyn_sessions (hash TEXT PRIMARY KEY, user TEXT NOT NULL, created INTEGER NOT NULL, seen INTEGER NOT NULL);
     CREATE TABLE IF NOT EXISTS lyn_tokens (hash TEXT PRIMARY KEY, user TEXT NOT NULL, name TEXT NOT NULL, created INTEGER NOT NULL, expires INTEGER NOT NULL)"

(** Whether they are there: reading makes none (localhost's cookies are those of every port, so another app's session comes
    here too) *)
let exist () = Sql.are_there ready [ "lyn_sessions"; "lyn_tokens" ]

let now () = int_of_float (Unix.time ())
let find id = match !finder with Some f -> f id | None -> None

(** The session a request brings: its hash and the user's id *)
let session (r : Http.Request.t) =
  match Http.Request.cookie r cookie with
  | Some t when String.length t >= 20 && String.length t <= 200 && exist () ->
      let h = Crypto.sha256_hex t in
      let n = now () in
      (match Sql.one "SELECT user, seen FROM lyn_sessions WHERE hash = ? AND seen > ? AND created > ?" [ `Text h; `Int (n - idle); `Int (n - longest) ] (fun r -> (Sql.text r "user", Sql.int r "seen")) with
       | Some (id, seen) ->
           if n - seen > 60 && not (Sql.only_looking ()) then ignore (Sql.run "UPDATE lyn_sessions SET seen = ? WHERE hash = ?" [ `Int n; `Text h ]);
           Some (h, id)
       | None -> None)
  | _ -> None

let bearer (r : Http.Request.t) =
  match Http.Request.header r "authorization" with
  | Some a when String.length a > 7 && String.lowercase_ascii (String.sub a 0 7) = "bearer " -> Some (String.trim (String.sub a 7 (String.length a - 7)))
  | _ -> None

module Slot = Ctx.Slot (struct type t = user option let name = "user" end)

(** Who is signed in *)
let current () =
  match Slot.get () with
  | Some u -> u
  | None ->
      let u =
        match Request.Slot.get () with
        | None -> None
        | Some r -> (
            match bearer r with
            | Some _ when not (exist ()) -> None
            | Some t ->
                Option.bind (Sql.one "SELECT user FROM lyn_tokens WHERE hash = ? AND expires > ?" [ `Text (Crypto.sha256_hex t); `Int (now ()) ] (fun r -> Sql.text r "user")) find
            | None -> Option.bind (session r) (fun (_, id) -> find id))
      in
      if Request.Slot.get () <> None then Slot.set u;
      u

(** Whether the database, where the sessions and often the users are, can't be read now *)
let unreadable () = match Sql.has_table "users" with true | false -> false | exception _ -> true

module Missing = Ctx.Slot (struct type t = unit let name = "user unread" end)

(** Whether who is signed in couldn't be read in this request. (The Admin Console can know without the database.) *)
let missing () = Missing.get () <> None && match Slot.get () with Some (Some _) -> false | _ -> true

(** What is only shown for who is signed in, with f: when the database can't be read, a visitor with a session gets the page
    as nobody (missing), instead of an error on a page that needs no database. It is asked once a request, and said in the
    log once a minute. Guards don't ask this way: nobody passes one because of it. *)
let shown ~missing f =
  let nobody = missing in
  let known () = match Slot.get () with Some (Some _) -> true | _ -> false in
  if Missing.get () <> None && not (known ()) then nobody
  else
    try f () with e when unreadable () ->
      if Request.Slot.get () <> None && not (known ()) then Missing.set ();
      Log.now_and_then "session" (Printf.sprintf "who is signed in can't be read, so pages are shown as to nobody: %s" (Mask.error e));
      nobody

let covers grant p =
  grant = "*" || grant = p
  || (String.length grant > 2 && String.ends_with ~suffix:".*" grant && String.length p > String.length grant - 1 && String.starts_with ~prefix:(String.sub grant 0 (String.length grant - 1)) p)

(** Every permission a user has: their own, their role's in lyn.json, and those the Admin Console's Access Control
    gives their role and groups *)
let permissions_of u = u.permissions @ Option.value ~default:[] (List.assoc_opt u.role !roles) @ Rbac.permissions ~id:u.id ~role:u.role

(* (what the user and lyn.json give is enough without the database) *)
let may u p =
  let some = List.exists (fun g -> covers g p) in
  p <> "" && (some u.permissions || some (Option.value ~default:[] (List.assoc_opt u.role !roles)) || some (Rbac.permissions ~id:u.id ~role:u.role))
let allowed p = shown ~missing:false (fun () -> match current () with Some u -> may u p | None -> false)
let has_role r = shown ~missing:false (fun () -> match current () with Some u -> u.role = r | None -> false)

let sign_in = "Sign in first"
let not_yours = "You may not do this"

(** The one who is signed in; nobody is an error the visitor sees as "Sign in first" *)
let need_user () = match current () with Some u -> u | None -> raise (Fail.Denied (401, sign_in))
let need p = let u = need_user () in if not (may u p) then raise (Fail.Denied (403, not_yours))

let secure () = match Request.Slot.get () with Some r -> Http.Request.https r | None -> false

let set_cookie ?(age = longest) v =
  let c = Ctx.current () in
  let text = Printf.sprintf "%s=%s; Path=/; HttpOnly; SameSite=Lax; Max-Age=%d%s" cookie v age (if secure () then "; Secure" else "") in
  (* the session's cookie once; another cookie (the Admin Console's) stays *)
  c.headers <- ("Set-Cookie", text) :: List.filter (fun (k, v) -> not (k = "Set-Cookie" && String.starts_with ~prefix:(cookie ^ "=") v)) c.headers

let drop () = match Request.Slot.get () with Some r -> (match session r with Some (h, _) -> ignore (Sql.run "DELETE FROM lyn_sessions WHERE hash = ?" [ `Text h ]) | None -> ()) | None -> ()

(** The hash of the session started last in this request *)
module Started = Ctx.Slot (struct type t = string let name = "session" end)

(** Starts a new session for a user; the one before it ends *)
let login (u : user) =
  if Request.Slot.get () = None then failwith "Auth.login needs a request to answer";
  tables ();
  drop ();
  let t = Crypto.random_token () in
  let n = now () in
  ignore (Sql.run "DELETE FROM lyn_sessions WHERE seen < ? OR created < ?" [ `Int (n - idle); `Int (n - longest) ]);
  ignore (Sql.run "INSERT INTO lyn_sessions VALUES (?, ?, ?, ?)" [ `Text (Crypto.sha256_hex t); `Text u.id; `Int n; `Int n ]);
  Started.set (Crypto.sha256_hex t);
  set_cookie t;
  Slot.set (Some u)

let logout () = drop (); set_cookie ~age:0 ""; if Request.Slot.get () <> None then Slot.set None

(** Ends every session and token of a user: after a new password, for example *)
let logout_everywhere id =
  tables ();
  ignore (Sql.run "DELETE FROM lyn_sessions WHERE user = ?" [ `Text id ]);
  ignore (Sql.run "DELETE FROM lyn_tokens WHERE user = ?" [ `Text id ])

(** A token for a program: it sends `Authorization: Bearer <token>`. Only its hash is kept, so show it one time. *)
let make_token ~name ?(days = 90) id =
  tables ();
  let t = "lyn_" ^ Crypto.random_token () in
  ignore (Sql.run "INSERT INTO lyn_tokens VALUES (?, ?, ?, ?, ?)" [ `Text (Crypto.sha256_hex t); `Text id; `Text name; `Int (now ()); `Int (now () + (days * 86400)) ]);
  t

let drop_tokens ~name id = tables (); Sql.run "DELETE FROM lyn_tokens WHERE user = ? AND name = ?" [ `Text id; `Text name ]

let hash password = Crypto.hash_password password

let nobody = lazy (hash (Crypto.random_hex 16))

(** Whether the password is the one hashed. For a user who isn't there give None: it takes as long, so the time doesn't
    tell who has an account. *)
let check password = function
  | Some h -> Crypto.verify_password password h
  | None -> ignore (Crypto.verify_password password (Lazy.force nobody)); false

(* ---- the accounts there are, for Studio's impersonation and the Admin Console ---- *)

let lister : (unit -> user list) option ref = ref None

(** How to list the app's accounts (Studio shows them to sign in as one). Without it, a `users` table is read. *)
let accounts f = lister := Some f

let user_json (u : user) : Json.t = Obj [ ("id", Str u.id); ("name", Str u.name); ("email", Str u.email); ("role", Str u.role) ]

(* a database that can't be read is an error, never "there is no such table": that would open the Admin Console *)
let has_table = Sql.has_table
let columns = Sql.column_names

(** Rows of the users table, as accounts: id, name, email, role (never a password). The first n of all, or of those that
    only picks: SQL about a column, given as SQL that is a text, and its values. *)
let table_accounts ?only n =
  if not (has_table "users") then []
  else
    let cols = columns "users" in
    let pick l = List.find_opt (fun c -> List.mem c cols) l in
    match pick [ "id" ] with
    | None -> []
    | Some _ ->
        let col l = match pick l with Some c -> Printf.sprintf "CAST(\"%s\" AS TEXT)" c | None -> "''" in
        let where, values = match only with Some (column, f) -> let sql, values = f (col [ column ]) in (" AND " ^ sql, values) | None -> ("", []) in
        Sql.all
          (Printf.sprintf "SELECT CAST(id AS TEXT) AS id, %s AS name, %s AS email, %s AS role FROM users WHERE id IS NOT NULL%s ORDER BY id LIMIT ?" (col [ "name"; "full_name"; "username"; "email" ]) (col [ "email" ]) (col [ "role" ]) where)
          (values @ [ `Int n ])
          (fun r -> let t k = match Sql.cell r k with Sqlite.Null -> "" | _ -> Sql.text r k in { id = t "id"; name = t "name"; email = t "email"; role = t "role"; permissions = [] })

let first n l = List.filteri (fun i _ -> i < n) l
let all_accounts n = match !lister with Some f -> first n (f ()) | None -> table_accounts n

(* Somebody is asked for, never looked for among the first so many: an administrator may come after thousands of customers *)

(** The first n accounts that have one of these roles (small letters; those of the accounts may be written in any) *)
let accounts_with_role n roles =
  match !lister with
  | Some f -> first n (List.filter (fun u -> List.mem (String.lowercase_ascii (String.trim u.role)) roles) (f ()))
  | None ->
      table_accounts n ~only:("role", fun role ->
          (Printf.sprintf "lower(trim(%s, char(9, 10, 12, 13, 32))) IN (%s)" role (String.concat ", " (List.map (fun _ -> "?") roles)), List.map (fun r -> `Text r) roles))

let in_table only = List.nth_opt (table_accounts 1 ~only) 0
let one_account same only = match !lister with Some f -> List.find_opt same (f ()) | None -> in_table only

(** The account with this id, and the row of the users table with it *)
let with_id id = ("id", fun c -> (c ^ " = ?", [ `Text id ]))
let account id = one_account (fun u -> u.id = id) (with_id id)
let table_account id = in_table (with_id id)

(** The account with this address, written in small or capital letters *)
let account_by_email email =
  let email = String.lowercase_ascii email in
  one_account (fun u -> String.lowercase_ascii u.email = email) ("email", fun c -> (Printf.sprintf "lower(%s) = ?" c, [ `Text email ]))

(* ---- impersonation: Studio signs in as someone else, and back ---- *)

let imp_ready = ref false
let imp_tables () = tables (); Sql.ensure imp_ready "CREATE TABLE IF NOT EXISTS lyn_impersonations (hash TEXT PRIMARY KEY, by TEXT NOT NULL)"

let session_hash () =
  match Started.get () with
  | Some h -> Some h
  | None -> ( match Request.Slot.get () with Some r -> Option.map fst (session r) | None -> None)

(** Who started the impersonation of this session: Some "" when nobody was signed in, None when it isn't one *)
let impersonator () =
  match session_hash () with
  | None -> None
  | Some _ when not (Sql.are_there imp_ready [ "lyn_impersonations" ]) -> None
  | Some h -> Sql.one "SELECT by FROM lyn_impersonations WHERE hash = ?" [ `Text h ] (fun r -> Sql.text r "by")

(** Signs in as the user with this id; the one signed in now is remembered, to go back to *)
let impersonate id =
  match find id with
  | None -> failwith (Printf.sprintf "The app finds no user %S: Auth.users tells it how" id)
  | Some u ->
      imp_tables ();
      let before = match impersonator () with Some b -> b | None -> (match current () with Some c -> c.id | None -> "") in
      login u;
      Option.iter (fun h -> ignore (Sql.run "INSERT OR REPLACE INTO lyn_impersonations VALUES (?, ?)" [ `Text h; `Text before ])) (Started.get ());
      u

(** Back to who was signed in before, or signed out *)
let stop_impersonating () =
  match impersonator () with
  | None -> ()
  | Some by -> (
      Option.iter (fun h -> ignore (Sql.run "DELETE FROM lyn_impersonations WHERE hash = ?" [ `Text h ])) (session_hash ());
      match if by = "" then None else find by with Some u -> login u | None -> logout ())
