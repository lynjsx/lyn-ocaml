(* Studio's API from inside (Studio.handle): who it answers, and each action where its edges are *)

module S = Lyn.Studio
module H = Lyn.Http

let ask ?(meth = "GET") ?(peer = "127.0.0.1") ?(headers = [ ("Host", "localhost"); ("X-Lyn-Studio", "1") ]) ?(body = "") path =
  let a = S.handle (H.Request.make ~peer ~body ~headers meth ("/_lyn/studio" ^ path)) in
  (a.status, match Json.parse a.body with Ok j -> j | Error _ -> Json.Str a.body)

let api ?meth ?body path = ask ?meth ?body ("/api/" ^ path)
let post path body = api ~meth:"POST" ~body path
let status (s, _) = s
let err (_, j) = Json.get_string j "error"
let says part r = Test.contains (err r) part

let () = Test.case "who Studio answers" (fun () ->
  Test.same (status (ask ~peer:"10.0.0.1" "/api/overview")) 403;
  Test.check "only this computer" (says "restricted to localhost" (ask ~peer:"10.0.0.1" "/api/overview"));
  Test.same (status (ask ~headers:[ ("Host", "localhost"); ("X-Forwarded-For", "203.0.113.9") ] "/api/overview")) 403;
  Test.check "a host name that isn't this computer's" (says "doesn't answer to the host name" (ask ~headers:[ ("Host", "evil.example") ] "/api/overview"));
  Test.check "another site" (says "other sites" (ask ~headers:[ ("Host", "localhost"); ("Sec-Fetch-Site", "cross-site") ] "/api/overview"));
  Test.check "another origin" (says "Cross-origin" (ask ~headers:[ ("Host", "localhost"); ("Origin", "http://evil.example") ] "/api/overview"));
  Test.same (List.map (fun (meth, p) -> status (ask ~meth p)) [ ("GET", ""); ("HEAD", "/"); ("POST", ""); ("GET", "/nothing"); ("GET", "/api/nothing") ]) [ 200; 200; 405; 404; 404 ];
  (* a guard of the app's: exactly true lets in, from anywhere; false, or an exception, doesn't *)
  Test.same (S.on ()) false;
  S.enable ~guard:(fun r -> match H.Request.header r "x-key" with Some "k" -> true | Some "boom" -> failwith "boom" | _ -> false) ~allowed_hosts:[ "studio.example" ] ~production:true ();
  Fun.protect ~finally:(fun () -> S.guard := None; S.hosts := []; S.in_production := false) (fun () ->
      Test.same (S.on ()) true;
      let from_afar key = status (ask ~peer:"10.0.0.1" ~headers:[ ("Host", "studio.example"); ("X-Lyn-Studio", "1"); ("X-Key", key) ] "/api/routes") in
      Test.same (List.map from_afar [ "k"; "no"; "boom" ]) [ 200; 403; 403 ];
      Test.check "with names allowed, only those" (says "host name" (ask "/api/routes"));
      Test.check "and the guard decides, on this computer too" (says "Forbidden" (ask ~headers:[ ("Host", "studio.example"); ("X-Lyn-Studio", "1") ] "/api/routes"));
      Test.check "nor another name" (says "host name" (ask ~peer:"10.0.0.1" ~headers:[ ("Host", "localhost"); ("X-Key", "k") ] "/api/routes"));
      S.enable ();
      Test.same (!S.guard <> None, !S.hosts, !S.in_production) (true, [], false)))

let () = Test.case "the parts, and what the compiler didn't write" (fun () ->
  let o = snd (api "overview") in
  Test.same (List.mem (Json.get_string o "navigation") [ "spa"; "mpa" ], Json.get_int o "filesCount", Json.get o "lastCompile") (true, 0, Some Json.Null);
  Test.check "the framework and its text" (Json.get o "framework" <> None && Json.get o "text" <> None);
  let r = snd (api "routes") in
  Test.check "the index page, with no layouts from lyno serve" (List.exists (fun p -> Json.get_string p "path" = "/" && Json.get p "layouts" = Some (Json.Arr [])) (Json.get_array r "pages"));
  Test.same (status (api "middlewares"), status (api "services"), status (api "diagnostics"), status (api "ui/catalog")) (200, 200, 200, 200))

let () = Test.case "the database: not there, and SQL that only reads" (fun () ->
  let opened = !Sql.opened in
  Sql.opened := None;
  Fun.protect ~finally:(fun () -> Sql.opened := opened) (fun () ->
      Test.same (Json.get (snd (api "db/tables")) "connected") (Some (Json.Bool false));
      Test.same (Json.get (snd (api "migrations")) "connected") (Some (Json.Bool false));
      Test.same (Json.get (snd (api "queue")) "connected") (Some (Json.Bool false));
      Test.same (List.map (fun p -> status (post p "{}")) [ "db/query"; "migrations/run"; "migrations/rollback"; "queue/work"; "queue/retry"; "queue/forget" ]) [ 400; 400; 400; 400; 400; 400 ];
      Test.same (status (api "db/rows?table=x")) 400);
  ignore (Sql.count "SELECT 1" []);
  Sql.batch "CREATE TABLE IF NOT EXISTS inside_t (id INTEGER PRIMARY KEY, name TEXT DEFAULT 'n', n REAL DEFAULT 1.5, k INTEGER DEFAULT 3, b BLOB, x DEFAULT (1+1))";
  ignore (Sql.run "INSERT INTO inside_t (name, b) VALUES ('a', x'00ff')" []);
  let cols = Json.get_array (List.find (fun t -> Json.get_string t "name" = "inside_t") (Json.get_array (snd (api "db/tables")) "tables")) "columns" in
  Test.same (List.map (fun c -> Json.get c "default") cols) [ Some Json.Null; Some (Json.Str "'n'"); Some (Json.Str "1.5"); Some (Json.Str "3"); Some Json.Null; Some (Json.Str "1+1") ];
  Test.same (List.map (fun c -> Json.get_string c "type") cols) [ "INTEGER"; "TEXT"; "REAL"; "INTEGER"; "BLOB"; "" ];
  let q ?(allow = false) sql = post "db/query" (Json.to_string (Obj [ ("sql", Str sql); ("allowWrite", Bool allow) ])) in
  Test.same (status (q "")) 400;
  Test.check "not SQL" (status (q "SELECT FROM") = 500 && says "isn't a SELECT" (q "SELEC nothing"));
  Test.check "nothing" (says "no statement" (q "-- just a comment"));
  Test.check "two" (says "more than one statement" (q "SELECT 1; SELECT 2"));
  Test.check "a write" (says "changes the database" (q "DELETE FROM inside_t"));
  (* SQLite calls all of these read-only: they change the connection, or make a file *)
  List.iter (fun sql -> Test.same (sql, status (q sql), says "isn't a SELECT" (q sql)) (sql, 403, true)) [ "BEGIN"; "ATTACH ':memory:' AS other"; "PRAGMA foreign_keys = 0"; "/* SELECT */ SAVEPOINT s"; "-- SELECT\nPRAGMA query_only = 1"; "EXPLAIN PRAGMA query_only = 1"; "EXPLAIN QUERY PLAN PRAGMA query_only = 1"; "EXPLAIN EXPLAIN SELECT 1" ];
  Test.same (List.map (fun sql -> status (q sql)) [ " \n/* a */ -- b\nselect 1"; "WITH a AS (SELECT 1 AS x) SELECT x FROM a"; "VALUES (1)"; "EXPLAIN SELECT 1"; "explain query plan SELECT 1; -- end" ]) [ 200; 200; 200; 200; 200 ];
  Test.same (List.map (fun (_, v) -> v) (List.hd (Lyn.Sqlite.query (Sql.db ()) "PRAGMA query_only" []))) [ Lyn.Sqlite.Int 0L ];
  Test.check "the second one isn't even prepared" (says "more than one statement" (q "SELECT 1; PRAGMA query_only = 1") && Sql.run "UPDATE inside_t SET n = n" [] = 1);
  (* a transaction that isn't ended isn't left to the app *)
  let s, j = q ~allow:true "BEGIN; UPDATE inside_t SET name = 'left open'" in
  Test.check "it says so" (s = 422 && Test.contains (Json.get_string j "error") "rolled back");
  Test.same (Sql.one "SELECT name FROM inside_t" [] (fun r -> Sql.text r "name")) (Some "a");
  Test.same (Sql.transaction (fun () -> 5)) 5;
  Test.same (status (q ~allow:true "BEGIN; UPDATE inside_t SET name = 'a'; COMMIT")) 200;
  Test.same (Json.get_int (snd (q ~allow:true "UPDATE inside_t SET name = 'b'")) "affected") 1;
  Test.check "a write that fails" (status (q ~allow:true "INSERT INTO nowhere VALUES (1)") = 500);
  Test.check "and one that fails as it runs" (says "UNIQUE" (q ~allow:true "INSERT INTO inside_t (id) SELECT id FROM inside_t"));
  Test.same (List.map (fun r -> Json.get r "b") (Json.get_array (snd (q "SELECT b FROM inside_t")) "rows")) [ Some (Json.Str "<2 bytes>") ];
  Test.check "a read that fails as it runs" (status (q "SELECT abs(-9223372036854775808)") = 500);
  Test.same (status (api "db/rows?table=nope"), status (api "db/rows")) (404, 404);
  let rows = snd (api "db/rows?table=inside_t&page=0&perPage=1000") in
  Test.same (Json.get_int rows "page", Json.get_int rows "perPage", Json.get rows "hasMore") (1, 100, Some (Json.Bool false));
  Sql.batch "DROP TABLE inside_t")

let () = Test.case "a table SQLite lists but can't count: that table says why, the others are there" (fun () ->
  let opened = !Sql.opened in
  let file = Filename.temp_file "lyn-studio" ".sqlite" in
  Sql.opened := None;
  Hashtbl.replace Lyn.Config.file "DATABASE" file;
  Fun.protect
    ~finally:(fun () ->
      Option.iter Lyn.Sqlite.close !Sql.opened;
      Sql.opened := opened;
      Hashtbl.remove Lyn.Config.file "DATABASE";
      (* (macOS's SQLite leaves the last two) *)
      List.iter (fun s -> Lyn.Remote.remove (file ^ s)) [ ""; "-wal"; "-shm" ])
    (fun () ->
      (* a full-text table whose rows are in a table that isn't there: SQLite lists it, and counting it fails *)
      Sql.batch "CREATE TABLE plain (x); CREATE VIRTUAL TABLE shapes USING fts5(x, content='missing');";
      let ts = Json.get_array (snd (api "db/tables")) "tables" in
      let one n = List.find (fun t -> Json.get_string t "name" = n) ts in
      Test.same (Json.get (one "plain") "rows", Json.get (one "shapes") "rows", Json.get (one "shapes") "columns") (Some (Json.Int 0L), Some Json.Null, Some (Json.Arr []));
      Test.check "and why" (Json.get_string (one "shapes") "error" <> "")))

let () = Test.case "a migration written in the code that fails says which one it is, and nothing of it stays" (fun () ->
  let ten = ("inside_010", "CREATE TABLE inside_ten (id INTEGER)") in
  Sql.migrate [];
  let said = match Sql.migrate [ ten; ("inside_011", "CREAT TABLE inside_eleven (id INTEGER)") ] with () -> "nothing" | exception Failure m -> m in
  Test.check said (String.starts_with ~prefix:"inside_011: " said && Test.contains said "CREAT");
  let made () = (Lyn.Sql.has_table "inside_ten", Sql.count "SELECT count(*) FROM lyn_migrations WHERE name LIKE 'inside_01%'" []) in
  Test.same (made ()) (false, 0);
  Sql.migrate [ ten ];
  Fun.protect ~finally:(fun () -> Sql.batch "DROP TABLE inside_ten; DELETE FROM lyn_migrations WHERE name = 'inside_010'") (fun () -> Test.same (made ()) (true, 1)))

let () = Test.case "migrations written in the code, and the queue with nothing in it" (fun () ->
  Sql.migrate [ ("inside_001", "CREATE TABLE IF NOT EXISTS inside_m (id INTEGER PRIMARY KEY)") ];
  let m = Json.get_array (snd (api "migrations")) "migrations" in
  Test.check "Sql.migrate's, as ran" (List.exists (fun j -> Json.get_string j "migration" = "inside_001 (Sql.migrate)" && Json.get_string j "status" = "ran") m);
  Test.same (Json.get_array (snd (post "migrations/rollback" "{}")) "rolledBack") [];
  let q = snd (api "queue") in
  Test.same (Json.get q "initialized", Json.get_int (Option.get (Json.get q "stats")) "pending") (Some (Json.Bool false), 0);
  Test.check "retry needs an id" (says "failed job id" (post "queue/retry" "{}"));
  Test.check "forget needs an id" (says "failed job id" (post "queue/forget" {|{"id":"","all":false}|}));
  Test.same (status (post "queue/retry" {|{"id":[1]}|}), status (post "queue/forget" {|{"id":{"a":1}}|}), status (post "queue/retry" {|{"all":"yes"}|})) (422, 422, 400);
  Test.same (Json.get_int (snd (post "queue/work" {|{"queue":" a, ,b ","maxJobs":1000}|})) "processed") 0;
  Test.same (post "queue/retry" {|{"id":12345}|}) (404, Json.Obj [ ("error", Str "No failed job has the id 12345") ]);
  Test.same (post "queue/forget" {|{"id":"x"}|}) (404, Json.Obj [ ("error", Str "No failed job has the id x") ]);
  Test.same (Json.get_int (snd (post "queue/retry" {|{"all":true}|})) "retried", Json.get_int (snd (post "queue/forget" {|{"all":"1"}|})) "removed") (0, 0))

let () = Test.case "caches, impersonation and secrets" (fun () ->
  let module C = Lyn.Cache in
  let c : (string, string) C.t = C.make ~seconds:60 ~name:"inside" () in
  C.put c "k" "the value";
  let n : (int, string) C.t = C.make ~seconds:60 ~name:"numbers" () in
  C.put n 5 "five";
  let f : (float, string) C.t = C.make ~seconds:60 () in
  C.put f 1.5 "x";
  let t : (int * string, string) C.t = C.make ~seconds:60 ~name:"tuples" () in
  C.put t (1, "a") "x";
  let ch : (in_channel, string) C.t = C.make ~seconds:60 ~name:"channels" () in
  C.put ch stdin "x";
  let gone : (string, string) C.t = C.make ~seconds:0 ~name:"gone" () in
  C.put gone "old" "x";
  let keys = List.map (fun j -> Json.get_string j "key") (Json.get_array (snd (api "cache")) "entries") in
  Test.check "the keys, not the values" (List.mem "inside: k" keys && List.mem "numbers: 5" keys && List.exists (fun k -> Test.contains k ": 1.5") keys && not (Test.contains (String.concat " " keys) "the value"));
  Test.check "a key of another shape, by its shape" (List.exists (fun k -> String.starts_with ~prefix:"tuples: #" k && k <> "tuples: #?") keys && List.mem "channels: #?" keys);
  Test.check "not one that ran out" (not (List.mem "gone: old" keys));
  Test.same (status (post "cache/forget" "{}")) 422;
  Test.same (Json.get (snd (post "cache/forget" {|{"key":"numbers: 5"}|})) "ok", Json.get (snd (post "cache/forget" {|{"key":"numbers: 6"}|})) "ok") (Some (Json.Bool true), Some (Json.Bool false));
  Test.same (C.find n 5) None;
  Test.same (status (post "cache/flush" "{}")) 200;
  Test.same (C.find c "k") None;
  (* impersonation: who, by id or email, and refusals *)
  Test.check "an id or an email" (says "account id or email" (post "impersonation/start" "{}"));
  Test.same (post "impersonation/start" {|{"email":"Nobody@Example.com"}|}) (404, Json.Obj [ ("error", Str "No account has the email nobody@example.com") ]);
  Test.same (post "impersonation/start" {|{"id":42}|}) (404, Json.Obj [ ("error", Str "No account has the id 42") ]);
  Test.same (status (post "impersonation/start" {|{"id":["42"]}|}), status (post "impersonation/start" "[]")) (422, 400);
  Test.same (Json.get (snd (post "impersonation/stop" "{}")) "isImpersonating") (Some (Json.Bool false));
  Test.same (Json.get (snd (api "impersonation")) "impersonatorId") (Some Json.Null);
  (* a secret's value only by POST, and only a key that is there *)
  Hashtbl.replace Lyn.Config.file "INSIDE_SECRET" "abcdefghijklmnopq";
  Test.same (status (post "env/reveal" {|{"key":"nope"}|}), status (post "env/reveal" "{}"), status (api "env/reveal")) (404, 404, 405);
  Test.same (Json.get_string (snd (post "env/reveal" {|{"key":"INSIDE_SECRET"}|})) "value") "abcdefghijklmnopq";
  Hashtbl.remove Lyn.Config.file "INSIDE_SECRET")

let () = Test.case "the UI kit's calls: what they need" (fun () ->
  Test.same (List.map (fun (p, b) -> status (post p b)) [ ("ui/add", "{}"); ("ui/crud", "{}"); ("ui/export", "{}"); ("ui/export", {|{"file":"../x.lyno"}|}); ("ui/export", {|{"file":"/etc/x.lyno"}|}); ("ui/install", "{}"); ("ui/remote/install", "{}") ])
    [ 400; 400; 400; 400; 400; 400; 400 ];
  Test.same (status (post "ui/export" {|{"file":"ui/pages/index.lyno"}|})) 404;
  Test.same (status (api "ui/remote/preview")) 400;
  Test.same (status (ask ~headers:[ ("Host", "localhost"); ("Sec-Fetch-Site", "same-origin") ] "/api/ui/remote/demo?file=a.lyno")) 400;
  Test.same (S.repo_branch (function "repo" -> "" | _ -> "")) (Lyn.Port_info.components_repo, "main");
  Test.same (S.repo_branch (function "repo" -> "o/r" | _ -> "dev")) ("o/r", "dev");
  Test.same (S.rel (Filename.concat (Sys.getcwd ()) "a/b.lyno"), S.rel "/elsewhere/c.lyno") ("a/b.lyno", "/elsewhere/c.lyno");
  Test.same (S.inside_root "/nonexistent/for/lyn.lyno") false;
  Test.check "a model that isn't a name" (says "isn't a name for a table" (post "ui/crud" {|{"model":"9lives"}|})))

let () = Test.case "an endpoint and a server function lyno serve said nothing about; navigation; the graph without lyno serve" (fun () ->
  let routes = !Lyn.Page.routes in
  Lyn.Page.endpoint "POST" "/hooks/in" ~name:"Hooks.incoming" ~guards:[ Lyn.Guard.Public ] ~cross_site:true (fun _ -> H.Response.text "ok");
  Lyn.Rpc.register "Inside.ping" ~guards:[ Lyn.Guard.Auth ] ~params:0 (fun _ () -> Json.Null);
  Fun.protect ~finally:(fun () -> Lyn.Page.routes := routes; Hashtbl.remove Lyn.Rpc.all "Inside.ping"; Lyn.App.it.spa <- false) (fun () ->
      let r = snd (api "routes") in
      Test.same (List.map (fun e -> (Json.get_string e "path", Json.get e "params")) (Json.get_array r "endpoints")) [ ("/hooks/in", Some (Json.Arr [])) ];
      let f = List.find (fun f -> Json.get_string f "function" = "Inside.ping") (Json.get_array r "serverFunctions") in
      Test.same (Json.get f "path", Json.get f "params", Json.get f "signature") (Some (Json.Str ""), Some (Json.Arr []), Some (Json.Str "Inside.ping"));
      Lyn.App.it.spa <- true;
      Test.same (Json.get_string (snd (api "overview")) "navigation") "spa");
  Unix.putenv "LYN_GRAPH" "";
  Test.same (api "graph") (500, Json.Obj [ ("error", Str "the component graph is made by `lyno serve`, and this program wasn't started by it") ]))

let () = Test.case "impersonating: by email, while impersonating, from nobody, and back" (fun () ->
  let ann = Auth.user ~id:"a1" ~name:"Ann" ~email:"Ann@Example.com" ~role:"admin" () in
  let bob = Auth.user ~id:"b2" ~name:"Bob" ~email:"bob@example.com" ~role:"clerk" () in
  let cy = Auth.user ~id:"c3" ~name:"Cy" ~email:"cy@example.com" ~role:"clerk" () in
  let who st = match Json.get st "currentUser" with Some (Obj _ as u) -> Json.get_string u "id" | _ -> "" in
  Auth.accounts (fun () -> [ ann; bob; cy ]);
  (* Cy is listed, but the app can't find Cy by id *)
  Auth.users (fun id -> List.find_opt (fun (u : Auth.user) -> u.id = id && id <> "c3") [ ann; bob ]);
  Fun.protect ~finally:(fun () -> Auth.lister := None; Auth.finder := None; Lyn.Auth.Slot.set None) (fun () ->
      Test.same (List.length (Json.get_array (snd (api "impersonation")) "accounts")) 3;
      Test.check "listed but not found" (status (post "impersonation/start" {|{"email":"cy@example.com"}|}) = 409);
      Auth.login ann;
      let st = snd (post "impersonation/start" {|{"email":"BOB@example.com"}|}) in
      Test.same (Json.get st "isImpersonating", Json.get st "impersonatorId", who st) (Some (Json.Bool true), Some (Json.Str "a1"), "b2");
      let st = snd (post "impersonation/start" {|{"id":"a1"}|}) in
      Test.same (Json.get st "impersonatorId", who st) (Some (Json.Str "a1"), "a1");
      let st = snd (post "impersonation/stop" "{}") in
      Test.same (Json.get st "isImpersonating", who st) (Some (Json.Bool false), "a1");
      Auth.logout ();
      let st = snd (post "impersonation/start" {|{"id":"b2"}|}) in
      Test.same (Json.get st "impersonatorId", who st) (Some Json.Null, "b2");
      let st = snd (post "impersonation/stop" "{}") in
      Test.same (Json.get st "isImpersonating", who st) (Some (Json.Bool false), ""));
  (* with no database and no list of accounts, nobody to choose; with a list, its accounts (a request of its own: no
     session from the sign-ins above) *)
  Lyn.Ctx.run @@ fun _ ->
  let opened = !Sql.opened in
  Sql.opened := None;
  Fun.protect ~finally:(fun () -> Sql.opened := opened; Auth.lister := None) (fun () ->
      Test.same (Json.get (snd (api "impersonation")) "accounts") (Some (Json.Arr []));
      Auth.accounts (fun () -> [ ann ]);
      Test.same (List.length (Json.get_array (snd (api "impersonation")) "accounts")) 1))

let () = Test.case "the queue: each state with its progress, a failed job forgotten by its id" (fun () ->
  let module Q = Lyn.Queue in
  Q.register "inside.fail" ~queue:"default" ~tries:1 (fun _ -> failwith "no");
  Q.register "inside.ok" ~queue:"default" ~tries:1 (fun _ -> ());
  Fun.protect ~finally:(fun () -> ignore (Sql.run "DELETE FROM lyn_jobs WHERE name LIKE 'inside.%'" [])) (fun () ->
      let f1 = Q.push { name = "inside.fail"; args = [] } in
      let f2 = Q.push { name = "inside.fail"; args = [] } in
      let ok = Q.push { name = "inside.ok"; args = [] } in
      Test.same (Q.work_some 10) 3;
      let waiting = Q.push ~after:3600. { name = "inside.ok"; args = [] } in
      let running = Q.push ~after:3600. { name = "inside.ok"; args = [] } in
      let odd = Q.push ~after:3600. { name = "inside.ok"; args = [] } in
      ignore (Sql.run "UPDATE lyn_jobs SET status = 'running' WHERE id = ?" [ `Int running ]);
      ignore (Sql.run "UPDATE lyn_jobs SET status = 'paused' WHERE id = ?" [ `Int odd ]);
      ignore (Sql.run "UPDATE lyn_jobs SET progress = 50, note = 'half' WHERE name LIKE 'inside.%'" []);
      let states = List.map (fun j -> (Json.get_int j "jobId", Json.get_string j "status")) (Option.value ~default:[] (Json.as_array (Q.progresses 20))) in
      Test.same (List.sort compare (List.filter (fun (id, _) -> List.mem id [ f1; ok; waiting; running; odd ]) states))
        (List.sort compare [ (f1, "failed"); (ok, "completed"); (waiting, "pending"); (running, "running"); (odd, "paused") ]);
      Test.same (status (post "queue/retry" {|{"id":null}|})) 400;
      let s, j = post "queue/forget" (Printf.sprintf {|{"id":%d}|} f1) in
      Test.same (s, Json.get_int j "removed") (200, 1);
      let first = Q.forget f2 in
      let again = Q.forget f2 in
      Test.same (first, again, Q.forget ok) (true, false, false)))

let () = Test.case "numbers past 2^53 and the smallest one, the overview's errors, migrations with none from the code, files that aren't names" (fun () ->
  let q sql = post "db/query" (Json.to_string (Obj [ ("sql", Str sql) ])) in
  Test.same (List.map (fun r -> Json.get r "n") (Json.get_array (snd (q "SELECT 9007199254740993 AS n UNION ALL SELECT -9223372036854775808 UNION ALL SELECT 9007199254740991")) "rows"))
    [ Some (Json.Str "9007199254740993"); Some (Json.Str "-9223372036854775808"); Some (Json.Int 9007199254740991L) ];
  let saved = !Lyn.Profiler.entries in
  Lyn.Profiler.entries := [ Json.Obj [ ("status", Int 500L) ]; Obj [ ("status", Int 200L); ("error", Str "boom") ]; Obj [ ("status", Int 200L); ("error", Null) ] ];
  Fun.protect ~finally:(fun () -> Lyn.Profiler.entries := saved) (fun () -> Test.same (Json.get_int (snd (api "overview")) "recentErrors") 2);
  let had = List.mem "lyn_migrations" (Sql.tables ()) in
  if had then Sql.batch "ALTER TABLE lyn_migrations RENAME TO keep_lyn_migrations";
  Fun.protect ~finally:(fun () -> if had then Sql.batch "ALTER TABLE keep_lyn_migrations RENAME TO lyn_migrations") (fun () ->
      Test.check "none from the code" (List.for_all (fun j -> not (Test.contains (Json.get_string j "migration") "(Sql.migrate)")) (Json.get_array (snd (api "migrations")) "migrations")));
  let dir = Filename.concat (Filename.get_temp_dir_name ()) (Printf.sprintf "lyn-files-%d" (Unix.getpid ())) in
  Sql.mkdir dir;
  let f = Filename.concat dir "studio.json" in
  Out_channel.with_open_bin f (fun oc -> output_string oc {|{"files":["ui/pages/index.lyno",3,null]}|});
  Fun.protect ~finally:(fun () -> Unix.putenv "LYN_STUDIO_DATA" ""; Lyn.Remote.remove dir) (fun () ->
      Unix.putenv "LYN_STUDIO_DATA" f;
      Test.same (S.project_files ()) [ "ui/pages/index.lyno" ]))

let () = Test.case "the overview when a migration that runs as the database opens fails: the database is there all the same" (fun () ->
  let opened = !Sql.opened and on_open = !Sql.on_open in
  let file = Filename.temp_file "lyn-opens" ".sqlite" in
  let d = Lyn.Sqlite.open_db file in
  Lyn.Sqlite.exec_batch d "CREATE TABLE one (id INTEGER); CREATE TABLE two (id INTEGER)";
  Lyn.Sqlite.close d;
  Sql.opened := None;
  Sql.on_open := (fun () -> failwith "002_bad.sql: syntax error");
  Hashtbl.replace Lyn.Config.file "DATABASE" file;
  Fun.protect
    ~finally:(fun () ->
      Option.iter Lyn.Sqlite.close !Sql.opened;
      Sql.opened := opened;
      Sql.on_open := on_open;
      Hashtbl.remove Lyn.Config.file "DATABASE";
      List.iter (fun s -> Lyn.Remote.remove (file ^ s)) [ ""; "-wal"; "-shm" ])
    (fun () ->
      let s, j = api "overview" in
      Test.same (s, Json.get j "dbConnected", Json.get j "dbDriver", Json.get j "tablesCount") (200, Some (Json.Bool true), Some (Json.Str "sqlite"), Some (Json.Int 2L))))

let () = Test.case "what Run now says of a run: one that goes on after the answer is no error" (fun () ->
  let said status ms error = (S.how_it_went { status; ms; error }).body in
  Test.same (List.map (fun (s, ms, e) -> said s ms e) [ ("ran", Some 1.234, None); ("running", None, None); ("failed", Some 2., Some "no tea"); ("skipped", None, Some "Not run") ])
    [ {|{"ok":true,"status":"ran","durationMs":1.23,"error":null}|}; {|{"ok":true,"status":"running","durationMs":null,"error":null}|}; {|{"ok":false,"status":"failed","durationMs":2,"error":"no tea"}|};
      {|{"ok":false,"status":"skipped","durationMs":null,"error":"Not run"}|} ])

let () = Test.case "a cache that can't say its keys: Studio says why, and lists none" (fun () ->
  let module C = Lyn.Cache in
  let saved = !C.caches in
  C.caches := saved @ [ { C.name = "broken"; keys = (fun () -> failwith "no keys"); forget_key = (fun _ -> false); flush = (fun () -> ()) } ];
  Fun.protect ~finally:(fun () -> C.caches := saved) (fun () ->
      let j = snd (api "cache") in
      Test.same (Json.get j "entries", Json.get j "error") (Some (Json.Arr []), Some (Json.Str "no keys"))))
