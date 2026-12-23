(** What Studio's and the Admin Console's pages show that differs between Lyn ports: the framework's name, language
    and file extension, the sections this port has, and the texts and code samples in OCaml. The pages themselves
    (lib/ui/* ) are the same files in every port; see docs/studio-api.md.

    Texts are trusted HTML written here (never user data): the pages put them in as they are. *)

let version = "0.2.2"

(** The Studio sections there are (tab.section); the page hides the others. Not here: db.connections (an app has one
    database), activity.workflows and activity.traces (Lyn OCaml has neither). Mails are kept in development only. *)
let studio_features () =
  [ "overview.summary"; "overview.env"; "overview.cache"; "routes.pages"; "routes.endpoints"; "routes.rpc"; "routes.services"; "routes.playground"; "graph";
    "auth.impersonation"; "auth.matrix"; "auth.global"; "auth.builtin"; "db.tables"; "db.sql"; "db.migrations"; "db.queue"; "activity.live"; "activity.schedules"; "ui.catalog"; "ui.remote"; "ui.crud";
    "ui.export"; "ui.install"; "profiler"; "diagnostics"; "diagnostics.files" ]
  @ if Config.production () then [] else [ "activity.mail" ]

(** Every Admin Console feature *)
let admin_features = [ "groups"; "login"; "devLogin"; "rbac"; "rbac.inspect"; "docs"; "csv.import"; "csv.export" ]

let components_repo = "lynjsx/ocaml-components"

let framework () : Json.t =
  Obj
    [ ("name", Str "Lyn OCaml"); ("id", Str "lyn-ocaml"); ("lang", Str "ocaml"); ("version", Str version); ("fileExt", Str ("." ^ App.it.extension)); ("runtime", Str "OCaml");
      ("runtimeVersion", Str Sys.ocaml_version); ("componentsRepo", Str components_repo);
      ("keywords", Arr (List.map (fun s -> Json.Str s) [ "lyno"; "ocaml"; "state"; "refuse"; "Sql"; "Auth"; "Page"; "Admin"; "Queue"; "Cache" ])) ]

let studio_text () : Json.t =
  Obj
    [ ("envEmpty", Str "No variables in <code>.env</code>: the app reads the <code>.env</code> beside lyn.json when it starts.");
      ("cacheEmpty", Str "Nothing is cached. Keep a slow result with <code>Cache.get c key (fun () -&gt; ...)</code>, where <code>let c = Cache.make ~seconds:60 ()</code>.");
      ("servicesEmpty", Str "No remote services. Call <code>Mesh.register \"billing\" \"http://billing:8080\" ~prefixes:[ \"Billing.\" ]</code> in a module of the app.");
      ("rpcPlaceholder", Str "Server function name (e.g. Ui.Pages.Index.add_note)");
      ("middlewareEmpty", Str "No global middleware: add one with <code>Middleware.use (fun next r -&gt; ...)</code>.");
      ("accountsEmpty", Str "No accounts found. Give the app a <code>users</code> table, or tell Lyn how to list them: <code>Auth.accounts (fun () -&gt; ...)</code>.");
      ("dbNotConnected", Str "No database yet: it opens on the first query, at lyn.json's <code>\"database\"</code> (database/app.sqlite).");
      ("queueEmpty", Str "No waiting or delayed jobs. Mark a function <code>[@job]</code> and push it: <code>Queue.push (welcome_job user_id)</code>.");
      ("queueProgressEmpty", Str "No progress told yet. Call <code>Queue.progress 50 \"Half way\"</code> inside a job.");
      ("liveEmpty", Str "No channels yet. A component follows one with <code>live \"orders\" (orders ())</code>, and one shows here once <code>Live.send \"orders\"</code> was called.");
      ("liveEventsEmpty", Str "No events yet. The app says that something changed with <code>Live.send \"orders\"</code>.");
      ("schedulesEmpty", Str "No scheduled tasks. Write <code>[@schedule \"0 3 * * *\"]</code> above a function: <code>let clean_up () = ...</code>.");
      ("schedulesNote", Str "The app runs its due tasks itself, in its own process, also under <code>lyno serve</code>. A task that still runs is left out: that is known to this server only, not to another copy of the app.");
      ("mailEmpty", Str "No mail yet. Mail sent with <code>Mail.send ~to_:\"ann@example.com\" ~subject:\"Hello\" \"Hello Ann\"</code> shows here, also from jobs and scheduled tasks.");
      ("crudAuthLabel", Str "Protect with <code>[@auth]</code>");
      ("bundlePlaceholder", Str "{\"schema\":\"lyn-ui/v1\",\"name\":\"MyCard\",\"source\":\"let MyCard ~title () = ...\"}") ]

let admin_text () : Json.t =
  Obj
    [ ("emptyTitle", Str "Quickstart — Mark functions with [@admin]");
      ( "emptyIntro",
        Str
          "No admin panels were found yet. Put <code>[@admin ...]</code> and a guard (<code>[@permission \"...\"]</code> or <code>[@role \"...\"]</code>) on a function in any <code>.lyno</code> or <code>.lml</code> file: its labelled parameters become the form's fields, and what it gives (<code>Admin.table</code>, <code>Admin.stats</code>, ...) is shown." );
      ( "emptyCode",
        Str
          ("(* ui/panels/users." ^ App.it.extension ^ " *)\n\
           [@admin group=\"Users\", view=\"table\", title=\"All users\"] [@permission \"users.see\"]\n\
           let all_users ?(search = \"\") () =\n\
          \  Admin.table [ \"name\"; \"email\" ]\n\
          \    (Sql.all \"SELECT name, email FROM users WHERE name LIKE ?\" [ `Text (\"%\" ^ search ^ \"%\") ]\n\
          \       (fun r -> [ Sql.text r \"name\"; Sql.text r \"email\" ]))\n\n\
           [@admin group=\"Users\", view=\"import\", title=\"Import users\", columns=\"name,email\"] [@permission \"users.edit\"]\n\
           let import_users ~csv () =\n\
          \  let rows = Admin.csv csv in\n\
          \  List.iter (fun r -> ignore (Sql.insert \"INSERT INTO users (name, email) VALUES (?, ?)\"\n\
          \    [ `Text (List.assoc \"name\" r); `Text (List.assoc \"email\" r) ])) rows;\n\
          \  Admin.stats [ (\"imported\", string_of_int (List.length rows)) ]\n") );
      ("discoveryAttribute", Str "[@admin]");
      ("discoveryRegistered", Str "Admin.register");
      ( "groupSnippet",
        Str
          "(* any module of the app: the tab \"{name}\" *)\n\
           let () = Admin.group {nameJson} ~icon:{iconJson} ~order:{order} ~description:{descriptionJson} ()\n\n\
           (* another panel in this tab *)\n\
           [@admin group={nameJson}, view=\"table\", title=\"New panel\", order={nextOrder}] [@permission \"{slug}.see\"]\n\
           let example_{slugIdent} () = Admin.table [ \"id\" ] []\n" );
      ("permissionAttr", Str "[@permission]");
      ( "rbacDbWarn",
        Str
          "<strong>No database:</strong> the permissions found in the app's source files are shown read-only. Roles and user groups are kept in the app's database (lyn.json's <code>\"database\"</code>), which opens on the first query." );
      ( "rbacNoPermissions",
        Str
          "No permissions match. Add <code>[@permission \"key\"]</code> to a function, <code>&lt;div permission=\"key\"&gt;</code> to markup, <code>allowed \"key\"</code> to code, a role in lyn.json's <code>\"roles\"</code>, or define one in the Permission Objects tab." ) ]

let admin_docs () : (string * Json.t) list = match Json.parse Admin_docs.text with Ok (Obj l) -> l | _ -> [ ("sections", Arr []) ]
