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
  if not !ready then (
    Sql.batch
      "CREATE TABLE IF NOT EXISTS lyn_sessions (hash TEXT PRIMARY KEY, user TEXT NOT NULL, created INTEGER NOT NULL, seen INTEGER NOT NULL);
       CREATE TABLE IF NOT EXISTS lyn_tokens (hash TEXT PRIMARY KEY, user TEXT NOT NULL, name TEXT NOT NULL, created INTEGER NOT NULL, expires INTEGER NOT NULL)";
    ready := true)

let now () = int_of_float (Unix.time ())
let find id = match !finder with Some f -> f id | None -> None

(** The session a request brings: its hash and the user's id *)
let session (r : Http.Request.t) =
  match Http.Request.cookie r cookie with
  | Some t when String.length t >= 20 && String.length t <= 200 ->
      tables ();
      let h = Crypto.sha256_hex t in
      let n = now () in
      (match Sql.one "SELECT user, seen FROM lyn_sessions WHERE hash = ? AND seen > ? AND created > ?" [ `Text h; `Int (n - idle); `Int (n - longest) ] (fun r -> (Sql.text r "user", Sql.int r "seen")) with
       | Some (id, seen) ->
           if n - seen > 60 then ignore (Sql.run "UPDATE lyn_sessions SET seen = ? WHERE hash = ?" [ `Int n; `Text h ]);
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
            | Some t ->
                tables ();
                Option.bind (Sql.one "SELECT user FROM lyn_tokens WHERE hash = ? AND expires > ?" [ `Text (Crypto.sha256_hex t); `Int (now ()) ] (fun r -> Sql.text r "user")) find
            | None -> Option.bind (session r) (fun (_, id) -> find id))
      in
      if Request.Slot.get () <> None then Slot.set u;
      u

let covers grant p =
  grant = "*" || grant = p
  || (String.length grant > 2 && String.ends_with ~suffix:".*" grant && String.length p > String.length grant - 1 && String.starts_with ~prefix:(String.sub grant 0 (String.length grant - 1)) p)

let may u p = p <> "" && List.exists (fun g -> covers g p) (u.permissions @ Option.value ~default:[] (List.assoc_opt u.role !roles))
let allowed p = match current () with Some u -> may u p | None -> false
let has_role r = match current () with Some u -> u.role = r | None -> false

let sign_in = "Sign in first"
let not_yours = "You may not do this"

(** The one who is signed in; nobody is an error the visitor sees as "Sign in first" *)
let need_user () = match current () with Some u -> u | None -> raise (Fail.Denied (401, sign_in))
let need p = let u = need_user () in if not (may u p) then raise (Fail.Denied (403, not_yours))

let secure () = match Request.Slot.get () with Some r -> Http.Request.https r | None -> false

let set_cookie ?(age = longest) v =
  let c = Ctx.current () in
  let text = Printf.sprintf "%s=%s; Path=/; HttpOnly; SameSite=Lax; Max-Age=%d%s" cookie v age (if secure () then "; Secure" else "") in
  c.headers <- ("Set-Cookie", text) :: List.filter (fun (k, _) -> k <> "Set-Cookie") c.headers

let drop () = match Request.Slot.get () with Some r -> (match session r with Some (h, _) -> ignore (Sql.run "DELETE FROM lyn_sessions WHERE hash = ?" [ `Text h ]) | None -> ()) | None -> ()

(** Starts a new session for a user; the one before it ends *)
let login (u : user) =
  if Request.Slot.get () = None then failwith "Auth.login needs a request to answer";
  tables ();
  drop ();
  let t = Crypto.random_token () in
  let n = now () in
  ignore (Sql.run "DELETE FROM lyn_sessions WHERE seen < ? OR created < ?" [ `Int (n - idle); `Int (n - longest) ]);
  ignore (Sql.run "INSERT INTO lyn_sessions VALUES (?, ?, ?, ?)" [ `Text (Crypto.sha256_hex t); `Text u.id; `Int n; `Int n ]);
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
