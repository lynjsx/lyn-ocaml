(** `lyno new`: a small app that works from the first start, and what `lyno make:page` and `make:component` write *)

(** The app's name from its folder: my-shop is "My Shop" *)
let title_of base =
  String.concat " " (List.map String.capitalize_ascii (List.filter (( <> ) "") (String.split_on_char ' ' (String.map (fun c -> if c = '-' || c = '_' || c = '.' then ' ' else c) base))))

type preset = Default | Minimal | Api | Saas

let presets = [ ("default", Default); ("minimal", Minimal); ("api", Api); ("saas", Saas) ]

let ignored = ".env\n.lyn-cache/\n/dist/\n/build/\n*.sqlite\n*.sqlite-*\n/storage/\n/data/\n*.log\n.DS_Store\n"

let common ~preset name ext = [
  ("lyn.json", Printf.sprintf {|{
  "name": %s,
  "version": "0.1.0",
  "styles": [%s],
  "pages": "ui/pages",
  "components": "ui/components",
  "extension": "%s",
  "public": "public",
  "cache": ".lyn-cache",
  "navigation": "spa",
  "database": "database/app.sqlite",
  "migrations": "database/migrations",%s
  "port": 8080
}
|} (Lyn.Json.to_string (Str (title_of name))) (if preset = Api then "" else {|"/app.css"|}) ext (if preset = Default || preset = Saas then "\n  \"login\": \"/login\",\n  \"roles\": { \"admin\": [\"*\"], \"member\": [] }," else ""));
  (".env", Printf.sprintf {|# Settings that stay on this computer: never commit this file.
# lyno serve runs in development; the program lyno build makes runs in production (LYN_ENV=production).
# Signs cookies and links: in production give one of your own (lyno key makes one)
APP_KEY=%s
# The database, when not lyn.json's "database"
# DATABASE=database/app.sqlite
|} (Lyn.Crypto.random_hex 32));
  (".gitignore", ignored);
  ("database/migrations/.gitkeep", "");
]

let pages ext = [
  ("ui/pages/layout." ^ ext, {|(* What every page has around it *)
let Layout ~children () =
  <div class="page">
    <header><a href="/">Home</a></header>
    <main>{children}</main>
  </div>
|});
  ("ui/pages/not_found." ^ ext, {|(* The page for an address that isn't there *)
let NotFound () =
  Page.title "Not found";
  <section>
    <h1>There is no such page</h1>
    <p><a href="/">To the first page</a></p>
  </section>
|});
  ("tests/pages.ml", {|let () =
  Test.case "the first page answers" (fun () -> Test.same (Test.get "/").status 200)

let () =
  Test.case "an address that isn't there" (fun () -> Test.same (Test.get "/nowhere").status 404)
|});
  ("public/app.css", {|body { margin: 0; font: 16px/1.6 system-ui, sans-serif; color: #1c1917; }
.page { max-width: 42rem; margin: 0 auto; padding: 1.5rem; }
input, button { font: inherit; padding: .4rem .7rem; }
form label { display: block; margin: .8rem 0; }
form label input { display: block; width: 100%; max-width: 20rem; box-sizing: border-box; }
.error, [role=alert] { color: #b91c1c; }
.muted { color: #78716c; }
|});
]

let minimal = [
  ("ui/pages/index", {|(* The page /. Its title is the name in lyn.json, until it has one of its own: Page.title "Welcome"; *)
[@route "GET", "/"]
let Index () =
  let count = state 0 in
  <section>
    <h1>It works</h1>
    <p>This page is ui/pages/index.lyno. Change it and the browser shows it at once.</p>
    <button onClick={fun _ -> count := !count + 1}>Clicked {count} times</button>
  </section>
|});
]

let default = [
  ("database/migrations/2026_01_01_000002_create_notes.sql", {|-- The notes of the first page. Migrations run in the order of their names when the database opens.
CREATE TABLE notes (id INTEGER PRIMARY KEY, text TEXT NOT NULL);

-- down
DROP TABLE notes;
|});
  ("ui/components/note_count", {|(* A component that others use: <NoteCount count={3} /> *)
let NoteCount ~count () =
  <p class="muted">{if count = 1 then "1 note" else string_of_int count ^ " notes"}</p>
|});
  ("ui/components/notes", {|type note = { id : int; text : string }

let notes () =
  Sql.all "SELECT id, text FROM notes ORDER BY id DESC" [] (fun r ->
      { id = Sql.int r "id"; text = Sql.text r "text" })

(* The browser may call it, and everybody may: [@auth] instead of [@public] is for who is signed in *)
[@server] [@public] [@rate_limit 30, 60]
let add_note text =
  let text = String.trim text in
  if text = "" then refuse "Write something first";
  ignore (Sql.insert "INSERT INTO notes (text) VALUES (?)" [ `Text text ]);
  notes ()

let Notes () =
  let shown = state (notes ()) in
  let text = state "" in
  let error = state "" in
  let save () =
    try
      shown := add_note !text;
      text := "";
      error := ""
    with Refused why -> error := why
  in
  <section>
    <NoteCount count={List.length !shown} />
    <form onSubmit={fun e -> Event.prevent e; save ()}>
      <input value={text} onInput={fun e -> text := Event.value e} aria-label="A new note" />
      <button>Add</button>
    </form>
    {if !error <> "" then <p class="error">{error}</p>}
    <ul>{List.map (fun n -> <li key={n.id}>{n.text}</li>) !shown}</ul>
  </section>
|});
  ("ui/pages/index", {|(* The page /. Its title is the name in lyn.json, until it has one of its own: Page.title "Notes"; *)
[@route "GET", "/"]
let Index () =
  <section>
    <h1>It works</h1>
    <p>This page is ui/pages/index.lyno. Change it and the browser shows it at once.</p>
    <Notes />
    <p><a href="/register">Sign up</a> or <a href="/login">sign in</a> to see <a href="/dashboard">your dashboard</a>.</p>
  </section>
|});
  ("ui/pages/dashboard", {|(* Only for who is signed in: everybody else is sent to /login *)
[@route "GET", "/dashboard"] [@auth]
let Dashboard () =
  let me = Auth.need_user () in
  Page.title "Dashboard";
  <section>
    <h1>Hello, {me.name}</h1>
    <p>You are signed in as {me.email}. This page is ui/pages/dashboard.lyno.</p>
    <button onClick={fun _ -> Ui.Account.sign_out (); Browser.load "/login"}>Sign out</button>
  </section>
|});
  ("tests/notes.ml", {|open Ui.Components

let () =
  Test.case "a note is kept" (fun () ->
      ignore (Notes.add_note "Milk");
      Test.same (List.length (Notes.notes ())) 1)

let () =
  Test.case "an empty note is refused" (fun () ->
      Test.same_text (Test.refused (fun () -> Notes.add_note "  ")) "Write something first")
|});
]

let account = [
  ("database/migrations/2026_01_01_000001_create_users.sql", {|-- The accounts. An address counts once, whatever its capitals.
CREATE TABLE users (
    id INTEGER PRIMARY KEY AUTOINCREMENT,
    name TEXT NOT NULL,
    email TEXT NOT NULL COLLATE NOCASE UNIQUE,
    password_hash TEXT NOT NULL,
    role TEXT NOT NULL DEFAULT 'member',
    created_at TEXT NOT NULL DEFAULT CURRENT_TIMESTAMP
);

-- down
DROP TABLE users;
|});
  ("ui/account", {|(* Signing up, in and out. The accounts are in the table users, which a file in database/migrations makes. *)

let user r = Auth.user ~id:(string_of_int (Sql.int r "id")) ~name:(Sql.text r "name") ~email:(Sql.text r "email") ~role:(Sql.text r "role") ()

(* Lyn asks this for every request of somebody who is signed in, so a role that was taken away is gone at once *)
let () = Auth.users (fun id -> Sql.one "SELECT * FROM users WHERE id = ?" [ `Text id ] user)

let find email = Sql.one "SELECT * FROM users WHERE email = ?" [ `Text email ] (fun r -> (user r, Sql.text r "password_hash"))

(* /orders?page=2, but not //other.example or https://other.example *)
let is_own_page s = s <> "" && s.[0] = '/' && not (String.starts_with ~prefix:"//" s) && String.for_all (fun c -> c > ' ' && c <> '\\') s

let password_rule s = if String.length s > 200 then Some "200 characters at most" else Validate.at_least 8 s

[@server] [@public] [@rate_limit 10, 300]
let register name email password =
  let name = String.trim name and email = String.trim email in
  Validate.need
    [ ("Name", Validate.required name); ("Name", Validate.at_most 80 name); ("Email", Validate.email email); ("Email", Validate.at_most 200 email);
      ("Password", password_rule password) ];
  let hash = Auth.hash password in (* before the look: it takes as long when the account is there already *)
  if find email <> None then refuse "There is an account with this email already. Sign in instead";
  ignore (Sql.insert "INSERT INTO users (name, email, password_hash) VALUES (?, ?, ?)" [ `Text name; `Text email; `Text hash ]);
  Auth.login (fst (Option.get (find email)))

[@server] [@public] [@rate_limit 10, 300]
let sign_in email password =
  let found = find (String.trim email) in
  (* without an account it takes as long, so that the time doesn't tell which accounts exist *)
  if not (Auth.check password (Option.map snd found)) then refuse "Wrong email or password";
  Auth.login (fst (Option.get found))

[@server] [@public]
let sign_out () = Auth.logout ()
|});
  ("ui/pages/login", {|[@route "GET", "/login"]
let Login ?(next = "/dashboard") () =
  (* where a guest wanted to go; only to a page of this app *)
  let next = if Ui.Account.is_own_page next then next else "/dashboard" in
  if Auth.current () <> None then Page.redirect next;
  let error = state "" in
  let send e =
    Event.prevent e;
    try Ui.Account.sign_in (Event.field e "email") (Event.field e "password"); Browser.load next
    with Refused why -> error := why
  in
  Page.title "Sign in";
  <section>
    <h1>Sign in</h1>
    <form onSubmit={send}>
      <label>Email <input type="email" name="email" autocomplete="username" required /></label>
      <label>Password <input type="password" name="password" autocomplete="current-password" required /></label>
      <button>Sign in</button>
    </form>
    {if !error <> "" then <p role="alert">{error}</p>}
    <p>No account yet? <a href="/register">Sign up</a></p>
  </section>
|});
  ("ui/pages/register", {|[@route "GET", "/register"]
let Register () =
  if Auth.current () <> None then Page.redirect "/dashboard";
  let error = state "" in
  let send e =
    Event.prevent e;
    try Ui.Account.register (Event.field e "name") (Event.field e "email") (Event.field e "password"); Browser.load "/dashboard"
    with Refused why -> error := why
  in
  Page.title "Sign up";
  <section>
    <h1>Sign up</h1>
    <form onSubmit={send}>
      <label>Name <input type="text" name="name" autocomplete="name" required /></label>
      <label>Email <input type="email" name="email" autocomplete="username" required /></label>
      <label>Password, 8 characters or more <input type="password" name="password" autocomplete="new-password" minlength="8" required /></label>
      <button>Sign up</button>
    </form>
    {if !error <> "" then <p role="alert">{error}</p>}
    <p>You have an account? <a href="/login">Sign in</a></p>
  </section>
|});
  ("tests/account.ml", {|open Ui

let () =
  Test.case "signing up, and the dashboard" (fun () ->
      Test.same (Test.get "/dashboard").status 303; (* to the sign-in page *)
      Account.register "Ann" "ann@example.com" "long enough";
      let ann = fst (Option.get (Account.find "ANN@example.com")) in
      Test.as_user ann (fun () -> Test.check "her name" (Test.contains (Test.get "/dashboard").body "Hello, Ann")))

let () =
  Test.case "signing in" (fun () ->
      Test.same_text (Test.refused (fun () -> Account.sign_in "ann@example.com" "another one")) "Wrong email or password";
      Test.same_text (Test.refused (fun () -> Account.sign_in "bob@example.com" "long enough")) "Wrong email or password";
      Account.sign_in "ann@example.com" "long enough")
|});
]

let saas = [
  ("database/migrations/2026_01_01_000002_create_projects.sql", {|-- Each project belongs to one account, and goes with it
CREATE TABLE projects (
    id INTEGER PRIMARY KEY AUTOINCREMENT,
    user_id INTEGER NOT NULL REFERENCES users (id) ON DELETE CASCADE,
    name TEXT NOT NULL,
    created_at TEXT NOT NULL DEFAULT CURRENT_TIMESTAMP
);

-- down
DROP TABLE projects;
|});
  ("ui/pages/index", {|(* The page /. Its title is the name in lyn.json, until it has one of its own: Page.title "Welcome"; *)
[@route "GET", "/"]
let Index () =
  <section>
    <h1>It works</h1>
    <p>Everybody has projects of their own here. This page is ui/pages/index.lyno.</p>
    <p><a href="/register">Sign up</a> or <a href="/login">sign in</a> to see <a href="/dashboard">your dashboard</a>.</p>
  </section>
|});
  ("ui/pages/dashboard", {|(* Only for who is signed in: everybody else is sent to /login *)
[@route "GET", "/dashboard"] [@auth]
let Dashboard () =
  let me = Auth.need_user () in
  let mine = Sql.count "SELECT count(*) FROM projects WHERE user_id = ?" [ `Text me.id ] in
  Page.title "Dashboard";
  <section>
    <h1>Hello, {me.name}</h1>
    <p>You have {mine} projects.</p>
    <p><a href="/projects">Your projects</a> · <a href="/settings">Your settings</a></p>
    <button onClick={fun _ -> Ui.Account.sign_out (); Browser.load "/login"}>Sign out</button>
  </section>
|});
  ("ui/pages/projects", {|type project = { id : int; name : string }

(* Every statement below asks who is signed in, so nobody sees or changes the projects of somebody else *)
let mine () =
  Sql.all "SELECT id, name FROM projects WHERE user_id = ? ORDER BY id DESC" [ `Text (Auth.need_user ()).id ] (fun r ->
      { id = Sql.int r "id"; name = Sql.text r "name" })

[@server] [@auth] [@rate_limit 60, 60]
let add_project name =
  let name = String.trim name in
  Validate.need [ ("Name", Validate.required name); ("Name", Validate.at_most 200 name) ];
  ignore (Sql.insert "INSERT INTO projects (user_id, name) VALUES (?, ?)" [ `Text (Auth.need_user ()).id; `Text name ]);
  mine ()

[@server] [@auth]
let delete_project id =
  if Sql.run "DELETE FROM projects WHERE id = ? AND user_id = ?" [ `Int id; `Text (Auth.need_user ()).id ] = 0 then refuse "You have no such project";
  mine ()

[@route "GET", "/projects"] [@auth]
let Projects () =
  let shown = state (mine ()) in
  let name = state "" in
  let error = state "" in
  let add () = try shown := add_project !name; name := ""; error := "" with Refused why -> error := why in
  let remove id = try shown := delete_project id; error := "" with Refused why -> error := why in
  Page.title "Projects";
  <section>
    <h1>Your projects</h1>
    <form onSubmit={fun e -> Event.prevent e; add ()}>
      <label>Name <input name="name" required value={name} onInput={fun e -> name := Event.value e} /></label>
      <button>Add</button>
    </form>
    {if !error <> "" then <p role="alert">{error}</p>}
    {if !shown = [] then <p>None yet.</p>}
    <ul>{List.map (fun p -> <li key={p.id}>{p.name} <button onClick={fun _ -> remove p.id}>Delete</button></li>) !shown}</ul>
    <p><a href="/dashboard">Dashboard</a></p>
  </section>
|});
  ("ui/pages/settings", {|[@server] [@auth] [@rate_limit 20, 60]
let rename_me name =
  let name = String.trim name in
  Validate.need [ ("Name", Validate.required name); ("Name", Validate.at_most 80 name) ];
  ignore (Sql.run "UPDATE users SET name = ? WHERE id = ?" [ `Text name; `Text (Auth.need_user ()).id ])

(* It signs the account out everywhere, here too *)
[@server] [@auth] [@rate_limit 5, 300]
let change_password old fresh =
  let me = Auth.need_user () in
  if not (Auth.check old (Option.map snd (Ui.Account.find me.email))) then refuse "The password now is another one";
  Validate.need [ ("Password", Ui.Account.password_rule fresh) ];
  ignore (Sql.run "UPDATE users SET password_hash = ? WHERE id = ?" [ `Text (Auth.hash fresh); `Text me.id ]);
  Auth.logout_everywhere me.id;
  Auth.logout ()

[@route "GET", "/settings"] [@auth]
let Settings () =
  let me = Auth.need_user () in
  let said = state "" in
  let error = state "" in
  let rename e =
    Event.prevent e;
    try rename_me (Event.field e "name"); said := "Saved."; error := "" with Refused why -> said := ""; error := why
  in
  let change e =
    Event.prevent e;
    try change_password (Event.field e "old") (Event.field e "password"); Browser.load "/login"
    with Refused why -> said := ""; error := why
  in
  Page.title "Settings";
  <section>
    <h1>Your settings</h1>
    <p>{me.email}</p>
    <form onSubmit={rename}>
      <label>Name <input name="name" required value={me.name} /></label>
      <button>Save</button>
    </form>
    <form onSubmit={change}>
      <label>Password now <input type="password" name="old" autocomplete="current-password" required /></label>
      <label>New password, 8 characters or more <input type="password" name="password" autocomplete="new-password" minlength="8" required /></label>
      <button>Change password</button>
    </form>
    {if !said <> "" then <p>{said}</p>}
    {if !error <> "" then <p role="alert">{error}</p>}
    <p><a href="/dashboard">Dashboard</a></p>
  </section>
|});
  ("tests/projects.ml", {|open Ui.Pages

let () =
  Test.case "a project belongs to one account" (fun () ->
      Ui.Account.register "Cy" "cy@example.com" "long enough";
      Ui.Account.register "Di" "di@example.com" "long enough";
      let user email = fst (Option.get (Ui.Account.find email)) in
      let as_ email f = Test.as_user (user email) (fun () -> Test.inside f) in
      let made = List.hd (as_ "cy@example.com" (fun () -> Projects.add_project "Secret plan")) in
      Test.same (as_ "di@example.com" Projects.mine) [];
      Test.same_text (Test.refused (fun () -> as_ "di@example.com" (fun () -> Projects.delete_project made.id))) "You have no such project";
      Test.same (as_ "cy@example.com" (fun () -> Projects.delete_project made.id)) [])
|});
]

let api = [
  ("ui/api/ping", {|(* An app without pages: every .lyno file may have endpoints *)

[@endpoint "GET", "/api/ping"] [@public]
let ping () = Response.json (Json.obj [ ("ok", Json.bool true); ("time", Json.int (int_of_float (Unix.time ()))) ])

(* {"name": "Ann"} *)
[@endpoint "POST", "/api/greet"] [@public] [@rate_limit 60, 60]
let greet () =
  let name = String.trim (Json.get_string (Request.json ()) "name") in
  if name = "" then refuse "Send a name";
  Response.json (Json.obj [ ("message", Json.str ("Hello, " ^ name)) ])
|});
  ("tests/ping.ml", {|let () =
  Test.case "the endpoint answers" (fun () -> Test.same (Test.get "/api/ping").status 200)
|});
]

(* a source file by its name without the ending: its text names files as they are called here *)
let ending ext (f, text) =
  if String.contains f '.' then (f, text)
  else (f ^ "." ^ ext, if ext = "lyno" then text else String.concat ("." ^ ext) (Str_split.on ".lyno" text))

let files ~ext ~preset name =
  let own = match preset with Default -> account @ default | Minimal -> minimal | Api -> api | Saas -> account @ saas in
  common ~preset name ext @ (if preset = Api then [] else pages ext) @ List.map (ending ext) own

(** What a new repository may have already *)
let fine = [ ".git"; ".gitignore"; "README.md"; "LICENSE"; ".DS_Store" ]

let write path text =
  Lyn.Sql.mkdir (Filename.dirname path);
  let oc = open_out_gen [ Open_wronly; Open_creat; Open_trunc; Open_binary ] (if Filename.basename path = ".env" then 0o600 else 0o644) path in
  output_string oc text;
  close_out oc

let make ?(ext = Lyn.Source_file.default) ?(preset = "default") dir =
  if not (List.mem ext Lyn.Source_file.extensions) then failwith (Printf.sprintf "Unknown extension '%s': Lyn's source files end in .lyno or .lml" ext);
  let which = match List.assoc_opt preset presets with Some p -> p | None -> failwith (Printf.sprintf "There is no preset '%s': default, minimal, api and saas" preset) in
  if dir = "" then failwith "Where to? lyno new my-app";
  if Sys.file_exists dir && not (Sys.is_directory dir) then failwith (dir ^ " is there already, and isn't a folder");
  let there = if Sys.file_exists dir then Array.to_list (Sys.readdir dir) else [] in
  (match List.find_opt (fun n -> not (List.mem n fine)) there with
   | Some n -> failwith (Printf.sprintf "%s has files in it already (%s): choose another folder, or an empty one" dir n)
   | None -> ());
  Lyn.Sql.mkdir dir;
  let base = Filename.basename (Unix.realpath dir) in
  List.iter
    (fun (f, text) ->
      let p = Filename.concat dir f in
      if f = ".gitignore" && List.mem f there then (
        (* a repository's own stays, with what Lyn needs below it *)
        let old = In_channel.with_open_bin p In_channel.input_all in
        let lines = List.map String.trim (String.split_on_char '\n' old) in
        let lacks = List.filter (fun l -> l <> "" && not (List.mem l lines)) (String.split_on_char '\n' text) in
        write p (old ^ (if old = "" || String.ends_with ~suffix:"\n" old then "" else "\n") ^ String.concat "" (List.map (fun l -> l ^ "\n") lacks)))
      else write p text)
    (files ~ext ~preset:which base);
  let tool = Where.tool () in
  Printf.printf "%s is made. Next:\n\n%s  %s serve\n\n" dir (if dir = "." then "" else Printf.sprintf "  cd %s\n" (Where.quote dir)) tool;
  Printf.printf "Then open http://127.0.0.1:8080%s\nStudio, the developer's tools: http://127.0.0.1:8080/_lyn/studio\n"
    (match which with Api -> "/api/ping" | Minimal -> "/" | _ -> "/ and sign up at http://127.0.0.1:8080/register")
