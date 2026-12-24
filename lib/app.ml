(** What lyn.json says, for the running app. The keys are those of every Lyn port (docs/project-structure.md); the
    OCaml port's own (styles, scripts, icon, login, roles, lang, head, host) and its old ones (title) are read too. *)

type t = {
  mutable name : string; mutable version : string; mutable lang : string; mutable title : string; mutable styles : string list; mutable scripts : string list;
  mutable icon : string; mutable login : string; mutable spa : bool; mutable public : string; mutable head : string; mutable host : string; mutable port : int; mutable port_named : bool;
  mutable cache : string; mutable database : string; mutable migrations : string; mutable pages : string; mutable components : string; mutable extension : string;
}

let it =
  { name = "app"; version = "0"; lang = "en"; title = ""; styles = []; scripts = []; icon = ""; login = ""; spa = true; public = "public"; head = ""; host = "127.0.0.1"; port = 8080; port_named = true;
    cache = ".lyn-cache"; database = "database/app.sqlite"; migrations = "database/migrations"; pages = "ui/pages"; components = "ui/components"; extension = Source_file.default }

(** The database when lyn.json names none: database/app.sqlite, or data/app.db in an app made before that *)
let default_database () = if (not (Sys.file_exists "database/app.sqlite")) && Sys.file_exists "data/app.db" then "data/app.db" else "database/app.sqlite"

(** The old names of lyn.json and the old folders, and what they are now: one line each *)
let notices (j : Json.t) =
  let has k = Json.get j k <> None in
  (if has "title" && has "name" then [ "lyn.json: \"title\" is now \"name\": both are there, and the app is called by its \"title\" until you remove it" ]
   else if has "title" then [ "lyn.json: \"title\" is now \"name\"" ] else [])
  @ (match Json.get j "navigation" with Some (Str "full") -> [ "lyn.json: \"navigation\": \"full\" is now \"mpa\"" ] | _ -> [])
  @ (if (not (has "database")) && Config.string "DATABASE" = "" && default_database () = "data/app.db" then [ "data/app.db: the database is now database/app.sqlite (or name it in lyn.json's \"database\")" ] else [])
  @ if Config.string "STORAGE" = "" && Sys.file_exists "data/files" then [ "data/files: stored files are now in storage/. This app's stay in data/files until you move them there (or set STORAGE)" ] else []

(** Said when nothing else names the port either: it was 8000 before lyn.json had one *)
let no_port = "lyn.json names no \"port\", so it is 8080 (it was 8000 before): write \"port\": 8000 to keep that"

let set (j : Json.t) =
  let s ?default k = Json.get_string ?default j k in
  let list k = List.filter_map Json.as_string (Json.get_array j k) in
  (* "title" was the app's name before lyn.json had the same keys in every port *)
  (* before, "name" was an id and "title" what the app is called: an app that has both keeps its title *)
  it.name <- (match (Json.get j "title", Json.get j "name") with Some (Str t), _ when t <> "" -> t | _, Some (Str n) when n <> "" -> n | _ -> "app");
  it.version <- s ~default:"0" "version"; it.lang <- s ~default:"en" "lang";
  it.title <- it.name; it.styles <- list "styles"; it.scripts <- list "scripts"; it.icon <- s "icon"; it.login <- s "login";
  it.spa <- (match s ~default:"spa" "navigation" with "full" | "mpa" | "ssr" -> false | _ -> true); it.public <- s ~default:"public" "public"; it.head <- s "head";
  it.host <- s ~default:"127.0.0.1" "host"; it.port <- Json.get_int ~default:8080 j "port"; it.port_named <- Json.get j "port" <> None;
  it.cache <- s ~default:".lyn-cache" "cache"; it.database <- s ~default:(default_database ()) "database";
  it.migrations <- s ~default:"database/migrations" "migrations"; it.pages <- s ~default:"ui/pages" "pages"; it.components <- s ~default:"ui/components" "components";
  it.extension <- (match s "extension" with e when List.mem e Source_file.extensions -> e | _ -> Source_file.default);
  Sql.file := it.database;
  Migrator.dir := it.migrations;
  Sql.on_open := Migrator.on_open;
  Auth.roles := List.map (fun (r, v) -> (r, match v with Json.Arr l -> List.filter_map Json.as_string l | _ -> [])) (match Json.get j "roles" with Some (Obj l) -> l | _ -> [])

(** Before the app's own code runs: its settings *)
let start text =
  (match Sys.getenv_opt "LYN_ROOT" with Some d -> Sys.chdir d | None -> ());
  Confine.program ();
  Task_process.start ();
  if Sys.getenv_opt "LYN_SOCKET" <> Some "1" then Config.fallback := "production";
  Config.load ".env";
  (match Json.parse text with Ok j -> set j | Error e -> failwith ("lyn.json: " ^ e));
  Storage.decide ();
  (* (a database that isn't SQLite's is said now, not at the first question) *)
  ignore (Sql.path ())
