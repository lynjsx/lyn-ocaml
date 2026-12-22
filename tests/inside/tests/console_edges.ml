(* The Admin Console at its edges: broken tables, an app whose account list fails, a proxy that says https, odd
   bodies and methods, and the small rules its answers are made of *)

module C = Lyn.Console
module H = Lyn.Http

let set k v = Hashtbl.replace Lyn.Config.file k v
let unset k = Hashtbl.remove Lyn.Config.file k
let with_env k v f = let old = Sys.getenv_opt k in Unix.putenv k v; Fun.protect ~finally:(fun () -> Unix.putenv k (Option.value ~default:"" old)) f
let local = [ ("Host", "localhost"); ("X-Lyn-Admin", "1") ]

let send ?(meth = "GET") ?(peer = "127.0.0.1") ?(headers = local) ?(body = "") path = C.handle (H.Request.make ~peer ~body ~headers meth ("/_lyn/admin" ^ path))
let api ?meth ?body ?headers p = let a = send ?meth ?body ?headers ("/api/" ^ p) in (a.status, match Json.parse a.body with Ok j -> j | Error _ -> Json.Str a.body)
let err (_, j) = Json.get_string j "error"
let set_cookie () = List.filter_map (fun (k, v) -> if k = "Set-Cookie" && String.starts_with ~prefix:"lyn_admin=" v then Some v else None) (Lyn.Ctx.current ()).headers
let cookie () = match set_cookie () with v :: _ -> List.hd (String.split_on_char ';' v) | [] -> raise (Test.Wrong "no lyn_admin cookie")
let fresh () = (Lyn.Ctx.current ()).headers <- []

(* a table that is there but can't be used: a view of the same name, with none of its columns *)
let broken table f =
  Sql.batch (Printf.sprintf "ALTER TABLE %s RENAME TO keep_%s; CREATE VIEW %s AS SELECT 1 AS x;" table table table);
  Fun.protect ~finally:(fun () -> Sql.batch (Printf.sprintf "DROP VIEW %s; ALTER TABLE keep_%s RENAME TO %s;" table table table)) f

let password f =
  set "LYN_ADMIN_PASSWORD" "pw";
  Fun.protect ~finally:(fun () -> unset "LYN_ADMIN_PASSWORD") f

let login ?(peer = "10.8.0.1") ?(headers = []) () = C.api_login (H.Request.make ~peer ~headers ~body:{|{"email":"admin","password":"pw"}|} "POST" "/_lyn/admin/api/login")

let () = Test.case "the small rules: slugs, field errors, lists of texts and of ids" (fun () ->
  Test.same (List.map C.slugify [ "Q4 Sales"; "  2026!!"; "A.B" ]) [ "q4-sales"; "2026"; "a-b" ];
  Test.same (C.field_errors "a b c: is wrong") (Json.Obj [ ("a b c", Arr [ Str "is wrong" ]) ]);
  Test.same (C.field_errors "a field whose name has spaces: and is long") (Json.Obj [ ("a field whose name has spaces", Arr [ Str "and is long" ]) ]);
  Test.same (C.field_errors "this name has spaces and is longer than thirty: so") (Json.Obj []);
  Test.same (C.field_errors ": nothing before") (Json.Obj []);
  Test.same (C.scalars (Obj []) "k", C.scalars (Obj [ ("k", Null) ]) "k", C.scalars (Obj [ ("k", Arr [ Str "a"; Int 2L ]) ]) "k") ([], [], [ "a"; "2" ]);
  Test.same (C.ints (Obj []) "k", C.ints (Obj [ ("k", Null) ]) "k", C.ints (Obj [ ("k", Arr [ Int 3L; Str "4" ]) ]) "k") ([], [], [ 3; 4 ]))

let () = Test.case "a session whose users table no longer has passwords ends" (fun () ->
  Sql.batch "CREATE TABLE users (id INTEGER PRIMARY KEY, email TEXT, password_hash TEXT, role TEXT);";
  Fun.protect ~finally:(fun () -> Sql.batch "DROP TABLE users") (fun () ->
      ignore (Sql.run "INSERT INTO users VALUES (1, 'ann@example.com', ?, 'admin')" [ `Text (Auth.hash "ann pw") ]);
      fresh ();
      let a = C.api_login (H.Request.make ~peer:"10.8.0.2" ~body:{|{"email":"ann@example.com","password":"ann pw"}|} "POST" "/_lyn/admin/api/login") in
      Test.same a.status 200;
      let c = cookie () in
      let kind () = match C.session (H.Request.make ~headers:[ ("Cookie", c) ] "GET" "/_lyn/admin") with Some s -> s.kind | None -> "none" in
      Test.same (kind ()) "table";
      Sql.batch "DROP TABLE users; CREATE TABLE users (id INTEGER PRIMARY KEY, email TEXT, role TEXT); INSERT INTO users VALUES (1, 'ann@example.com', 'admin');";
      Test.same (kind ()) "none"))

let () = Test.case "behind a trusted proxy that says https, the cookie is Secure" (fun () ->
  password (fun () ->
      fresh ();
      Test.same (login ~headers:[ ("X-Forwarded-Proto", "https") ] ()).status 200;
      Test.check "not Secure from a proxy it doesn't trust" (List.for_all (fun v -> not (Test.contains v "Secure")) (set_cookie ()));
      set "TRUSTED_PROXIES" "10.8.0.1";
      Fun.protect ~finally:(fun () -> unset "TRUSTED_PROXIES") (fun () ->
          fresh ();
          Test.same (login ~headers:[ ("X-Forwarded-Proto", "https") ] ()).status 200;
          Test.check "Secure" (List.exists (fun v -> Test.contains v "; Secure") (set_cookie ())))))

let () = Test.case "when the console's sessions table can't be used: signed out, and a 500 that says why only in development" (fun () ->
  password (fun () ->
      fresh ();
      Test.same (login ()).status 200;
      let c = cookie () in
      Test.same (api ~headers:(("Cookie", c) :: local) "schema" |> fst) 200;
      ignore (C.tables ());
      broken "lyn_admin_sessions" (fun () ->
          fresh ();
          let out = C.api_logout (H.Request.make ~headers:[ ("Cookie", c) ] "POST" "/_lyn/admin/api/logout") in
          Test.same out.status 200;
          Test.check "the cookie is cleared all the same" (List.exists (fun v -> Test.contains v "Max-Age=0") (set_cookie ()));
          Test.same (fst (api ~headers:(("Cookie", c) :: local) "schema")) 401;
          let attempt () = api ~meth:"POST" ~body:{|{"email":"admin","password":"pw"}|} "login" in
          Test.same (attempt ()) (500, Json.Obj [ ("ok", Bool false); ("error", Str "Internal Server Error") ]);
          with_env "LYN_ENV" "development" (fun () ->
              let s, j = attempt () in
              Test.check "development says what failed" (s = 500 && Json.get_string j "error" <> "Internal Server Error" && Json.get_string j "error" <> "")))))

let () = Test.case "when the app's own sessions can't be made, the console's still is" (fun () ->
  Sql.batch "CREATE TABLE users (id INTEGER PRIMARY KEY, email TEXT, password_hash TEXT, role TEXT);";
  Fun.protect ~finally:(fun () -> Sql.batch "DROP TABLE users") (fun () ->
      ignore (Sql.run "INSERT INTO users VALUES (1, 'ann@example.com', ?, 'admin')" [ `Text (Auth.hash "ann pw") ]);
      Sql.batch "CREATE TABLE IF NOT EXISTS lyn_sessions (hash TEXT PRIMARY KEY, user TEXT NOT NULL, created INTEGER NOT NULL, seen INTEGER NOT NULL);";
      (* the app knows the account, so signing in to the console tries to sign in to the app too: that fails, quietly *)
      Auth.users (fun id -> if id = "1" then Some (Auth.user ~id:"1" ~name:"Ann" ~email:"ann@example.com" ~role:"admin" ()) else None);
      Fun.protect ~finally:(fun () -> Auth.finder := None) @@ fun () ->
      broken "lyn_sessions" (fun () ->
          fresh ();
          let r = H.Request.make ~peer:"10.8.0.3" ~headers:[ ("Cookie", "lyn_session=" ^ String.make 32 'a') ] ~body:{|{"email":"ann@example.com","password":"ann pw"}|} "POST" "/_lyn/admin/api/login" in
          Lyn.Request.Slot.set r;
          Test.same (C.api_login r).status 200;
          Test.check "the console's cookie" (set_cookie () <> []);
          Test.same (C.api_logout r).status 200)))

let () = Test.case "an app whose account list fails: no quick sign-in, no one to inspect, no users in Access Control" (fun () ->
  Auth.accounts (fun () -> failwith "the directory is down");
  Fun.protect ~finally:(fun () -> Auth.lister := None; Lyn.Admin.guard := None; Lyn.Auth.Slot.set None) (fun () ->
      with_env "LYN_ENV" "development" (fun () ->
          let here = H.Request.make ~headers:[ ("Host", "localhost") ] "GET" "/" in
          Test.check "the developer, here" (C.quick_login here);
          Test.same (C.dev_accounts here, C.dev_accounts (H.Request.make "GET" "/")) ([], []));
      Lyn.Admin.protect (fun _ -> true);
      Lyn.Auth.Slot.set (Some (Auth.user ~id:"b1" ~name:"Boss" ~role:"admin" ~permissions:[ "*" ] ()));
      Test.same (err (api "rbac/inspect?userId=someone")) "No user has the id someone";
      Test.same (Json.get (snd (api "rbac")) "users") (Some (Json.Arr []))))

let () = Test.case "Access Control when its tables are broken: empty lists, and a failed change is a 500" (fun () ->
  Lyn.Admin.protect (fun _ -> true);
  Fun.protect ~finally:(fun () -> Lyn.Admin.guard := None; Lyn.Auth.Slot.set None) (fun () ->
      Lyn.Auth.Slot.set (Some (Auth.user ~id:"b1" ~name:"Boss" ~role:"admin" ~permissions:[ "*" ] ()));
      Lyn.Rbac.ensure ();
      let accounts = [ Auth.user ~id:"u5" ~name:"" ~email:"" ~role:"clerk" (); Auth.user ~id:"u6" ~name:"" ~email:"six@example.com" ~role:"clerk" () ] in
      Auth.accounts (fun () -> accounts);
      Fun.protect ~finally:(fun () -> Auth.lister := None) (fun () ->
          Test.same (List.map (fun u -> Json.get_string u "name") (Json.get_array (snd (api "rbac")) "users")) [ "#u5"; "six@example.com" ];
          broken "lyn_rbac_roles" (fun () ->
              broken "lyn_rbac_permissions" (fun () ->
                  broken "lyn_rbac_groups" (fun () ->
                      let s, st = api "rbac" in
                      Test.same (s, Json.get st "roles", Json.get st "groups") (200, Some (Json.Arr []), Some (Json.Arr []));
                      Test.same (fst (api "schema")) 200;
                      let s, i = api "rbac/inspect?userId=u5" in
                      Test.same (s, Json.get i "roles", Json.get i "groups") (200, Some (Json.Arr []), Some (Json.Arr []));
                      Test.same (api ~meth:"POST" ~body:{|{"name":"Team"}|} "rbac/roles") (500, Json.Obj [ ("ok", Bool false); ("error", Str "Internal Server Error") ]);
                      with_env "LYN_ENV" "development" (fun () ->
                          Test.same (err (api ~meth:"POST" ~body:{|{"name":"Team"}|} "rbac/roles")) {|Failure("SQLite prepare error: no such column: slug")|}))))));
  (* before there are tables, there is nothing in them *)
  let was = !Lyn.Rbac.present in
  Lyn.Rbac.present := Some false;
  Fun.protect ~finally:(fun () -> Lyn.Rbac.present := was) (fun () -> Test.same (Lyn.Rbac.roles (), Lyn.Rbac.groups ()) ([], [])))

let () = Test.case "requests the console turns down: no body, no id, the wrong method" (fun () ->
  Lyn.Admin.protect (fun _ -> true);
  Fun.protect ~finally:(fun () -> Lyn.Admin.guard := None; Lyn.Auth.Slot.set None) (fun () ->
      Lyn.Auth.Slot.set (Some (Auth.user ~id:"b1" ~name:"Boss" ~role:"admin" ~permissions:[ "*" ] ()));
      Test.same (api ~meth:"POST" "invoke") (400, Json.Obj [ ("ok", Bool false); ("error", Str "Specify an admin item id") ]);
      Test.same (fst (api ~meth:"POST" ~body:{|{"id":"admin_rpc:Shop.totals","args":null}|} "invoke")) 200;
      Test.same (fst (api ~meth:"HEAD" "schema"), (send ~meth:"HEAD" "").status, (send ~meth:"POST" "").status) (200, 200, 405);
      Test.same (api ~meth:"POST" "rbac/roles") (400, Json.Obj [ ("ok", Bool false); ("error", Str "JSON payload required") ]);
      Test.same (fst (api ~meth:"POST" "rbac/groups"), fst (api ~meth:"POST" ~body:"" "rbac/permissions")) (400, 400);
      let g = snd (api ~meth:"POST" ~body:{|{"name":"Night shift","slug":"nights"}|} "rbac/groups") in
      let group = Option.get (Json.get g "group") in
      Test.same (Json.get_string group "slug") "nights";
      ignore (Lyn.Rbac.delete_group (Json.get_int group "id"));
      (* someone who may use Access Control but isn't an administrator: a role that isn't there grants nothing *)
      Lyn.Auth.Slot.set (Some (Auth.user ~id:"m2" ~name:"Manager" ~role:"manager" ~permissions:[ "admin.rbac" ] ()));
      Test.same (api ~meth:"DELETE" "rbac/roles?id=987654") (200, Json.Obj [ ("ok", Bool true); ("deleted", Bool false) ])));
  with_env "LYN_ENV" "development" (fun () ->
      let s, j = api ~meth:"POST" ~body:"" "dev-login" in
      Test.same (s, Json.get_string j "error") (422, "Specify an admin account id"))

let () = Test.case "a group's panels counted by their kind" (fun () ->
  let old = !Lyn.Admin.panels in
  Lyn.Admin.protect (fun _ -> true);
  Fun.protect ~finally:(fun () -> Lyn.Admin.panels := old; Lyn.Admin.guard := None) (fun () ->
      Lyn.Admin.panels := [];
      List.iteri (fun i view -> Lyn.Admin.add (Printf.sprintf "Q.f%d" i) ~group:"Q4 2026" ~kind:"query" ~title:"T" ~order:i ~guards:[] ~params:[] ~view (fun _ -> Lyn.Admin.text "")) [ "table"; "stats"; "table" ];
      let g = List.hd (Json.get_array (snd (api "schema")) "groups") in
      Test.same (Json.get_string g "slug", Json.get g "types") ("q4-2026", Some (Json.Obj [ ("table", Int 2L); ("stats", Int 1L) ]))))

let () = Test.case "a role and a group changed by their id; custom permissions with a label and a category" (fun () ->
  Lyn.Admin.protect (fun _ -> true);
  Fun.protect ~finally:(fun () -> Lyn.Admin.guard := None; Lyn.Auth.Slot.set None) (fun () ->
      Lyn.Auth.Slot.set (Some (Auth.user ~id:"b1" ~name:"Boss" ~role:"admin" ~permissions:[ "*" ] ()));
      let id_in k (_, j) = Json.get_int (Option.get (Json.get j k)) "id" in
      let rid = id_in "role" (api ~meth:"POST" ~body:{|{"name":"Packers","permissions":["orders.pack"]}|} "rbac/roles") in
      let s, j = api ~meth:"POST" ~body:(Printf.sprintf {|{"id":%d,"name":"Packers 2","permissions":["orders.pack","orders.see"]}|} rid) "rbac/roles" in
      Test.same (s, Json.get_string (Option.get (Json.get j "role")) "name") (200, "Packers 2");
      let gid = id_in "group" (api ~meth:"POST" ~body:(Printf.sprintf {|{"name":"Floor","roleIds":[%d]}|} rid) "rbac/groups") in
      let s, j = api ~meth:"POST" ~body:(Printf.sprintf {|{"id":"%d","name":"Floor 2","roleIds":[%d]}|} gid rid) "rbac/groups" in
      Test.same (s, Json.get_string (Option.get (Json.get j "group")) "name") (200, "Floor 2");
      Test.same (fst (api ~meth:"POST" ~body:{|{"key":"orders.pack","label":"Pack orders","category":"Warehouse","description":"d"}|} "rbac/permissions")) 200;
      let p = List.find (fun p -> Json.get_string p "key" = "orders.pack") (Json.get_array (snd (api "rbac")) "permissions") in
      Test.same (Json.get_string p "label", Json.get_string p "category", Json.get p "isCustom") ("Pack orders", "Warehouse", Some (Json.Bool true));
      (* without them, made from the key *)
      Test.same (fst (api ~meth:"POST" ~body:{|{"key":"orders.ship_out"}|} "rbac/permissions")) 200;
      let p = List.find (fun p -> Json.get_string p "key" = "orders.ship_out") (Json.get_array (snd (api "rbac")) "permissions") in
      Test.same (Json.get_string p "label", Json.get_string p "category", Json.get p "isCustom") (Lyn.Rbac.humanize "orders.ship_out", Lyn.Rbac.category_of "orders.ship_out", Some (Json.Bool true));
      Test.check "a label and a category all the same" (Json.get_string p "label" <> "" && Json.get_string p "category" <> "");
      ignore (api ~meth:"DELETE" "rbac/permissions?key=orders.ship_out");
      (* a row written by hand, or by another tool, with neither: the list makes them from the key too *)
      ignore (Sql.run "INSERT INTO lyn_rbac_permissions (key, label, category) VALUES ('orders.ship_out', '', '')" []);
      let p = List.find (fun p -> Json.get_string p "key" = "orders.ship_out") (Json.get_array (snd (api "rbac")) "permissions") in
      Test.same (Json.get_string p "label", Json.get_string p "category") (Lyn.Rbac.humanize "orders.ship_out", Lyn.Rbac.category_of "orders.ship_out");
      ignore (api ~meth:"DELETE" "rbac/permissions?key=orders.ship_out");
      ignore (Lyn.Rbac.delete_group gid); ignore (Lyn.Rbac.delete_role rid); ignore (api ~meth:"DELETE" "rbac/permissions?key=orders.pack")))

let () = Test.case "the permissions Studio's data names, and data that isn't what it should be" (fun () ->
  let dir = Filename.concat (Filename.get_temp_dir_name ()) (Printf.sprintf "lyn-perms-%d" (Unix.getpid ())) in
  Sql.mkdir dir;
  let put text = let f = Filename.concat dir "studio.json" in Out_channel.with_open_bin f (fun oc -> output_string oc text); f in
  Fun.protect ~finally:(fun () -> Unix.putenv "LYN_STUDIO_DATA" "") (fun () ->
      Unix.putenv "LYN_STUDIO_DATA" (put {|{"permissions":[{"key":"a.b","sources":[{"kind":"x"}]},{"key":3},{"sources":[]}]}|});
      Test.same (C.studio_permissions ()) [ ("a.b", [ Json.Obj [ ("kind", Str "x") ] ]) ];
      Unix.putenv "LYN_STUDIO_DATA" (put "[1, 2]");
      Test.same (C.studio_permissions ()) []))
