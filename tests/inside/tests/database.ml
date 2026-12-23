(* The connection to the database at its edges: a transaction that ends inside its block, one whose COMMIT fails, a
   statement that has a time limit, a file that is replaced in the middle of something, addresses of files, .env *)

module S = Lyn.Sqlite
module C = Lyn.Config

let said f = match f () with _ -> "" | exception Failure m -> m
let count db sql = S.scalar_int db sql []
let run db sql = ignore (S.execute db sql [])
let ended = "This transaction is over"

let with_db f = let db = S.open_db ":memory:" in Fun.protect ~finally:(fun () -> S.close db) (fun () -> S.exec_batch db "CREATE TABLE t (n INTEGER PRIMARY KEY)"; f db)

let () = Test.case "a transaction that ends inside its block: what follows isn't written without one" (fun () ->
  with_db (fun db ->
      run db "INSERT INTO t VALUES (1)";
      let after = ref 0 in
      let whole = said (fun () ->
          S.transaction db (fun () ->
              run db "INSERT INTO t VALUES (2)";
              S.on_commit db (fun () -> incr after);
              Test.check "SQLite says why" (said (fun () -> run db "INSERT OR ROLLBACK INTO t VALUES (1)") <> "");
              (* the app goes on, as if nothing had happened *)
              Test.check "a statement is refused" (Test.contains (said (fun () -> run db "INSERT INTO t VALUES (3)")) ended);
              Test.check "a question too" (Test.contains (said (fun () -> ignore (count db "SELECT count(*) FROM t"))) ended);
              Test.check "and a transaction inside" (Test.contains (said (fun () -> S.transaction db (fun () -> ()))) ended))) in
      Test.check "the block is an error, not a success" (Test.contains whole ended);
      Test.same (count db "SELECT count(*) FROM t", !after) (1, 0);
      (* COMMIT by hand is the same mistake, and inside a savepoint too *)
      Test.check "COMMIT in the block" (Test.contains (said (fun () -> S.transaction db (fun () -> S.exec_batch db "INSERT INTO t VALUES (4); COMMIT"))) ended);
      Test.check "ROLLBACK two deep" (Test.contains (said (fun () -> S.transaction db (fun () -> S.transaction db (fun () -> S.exec_batch db "ROLLBACK"); run db "INSERT INTO t VALUES (5)"))) ended);
      S.transaction db (fun () -> run db "INSERT INTO t VALUES (6)"; S.on_commit db (fun () -> incr after));
      Test.same (S.query db "SELECT n FROM t ORDER BY n" [] |> List.map (fun r -> S.row_int r "n"), !after) ([ 1; 4; 6 ], 1)))

let () = Test.case "what waits for the commit goes with the savepoint that is taken back" (fun () ->
  with_db (fun db ->
      let ran = ref [] in
      let later n = S.on_commit db (fun () -> ran := n :: !ran) in
      S.transaction db (fun () ->
          later 1;
          (try S.transaction db (fun () -> later 2; run db "INSERT INTO t VALUES (2)"; failwith "no") with Failure _ -> ());
          S.transaction db (fun () -> later 3);
          Test.same !ran []);
      Test.same (List.rev !ran, count db "SELECT count(*) FROM t") ([ 1; 3 ], 0)))

let () = Test.case "a COMMIT that fails: the transaction is taken back, and the next one begins" (fun () ->
  with_db (fun db ->
      S.exec_batch db "PRAGMA foreign_keys = ON; CREATE TABLE child (t INTEGER REFERENCES t (n) DEFERRABLE INITIALLY DEFERRED)";
      let after = ref 0 in
      Test.check "the database says no at the end" (Test.contains (said (fun () -> S.transaction db (fun () -> run db "INSERT INTO child VALUES (9)"; S.on_commit db (fun () -> incr after)))) "FOREIGN KEY");
      Test.same (S.in_transaction db, count db "SELECT count(*) FROM child", !after) (false, 0, 0);
      S.transaction db (fun () -> run db "INSERT INTO t VALUES (9)"; run db "INSERT INTO child VALUES (9)");
      Test.same (count db "SELECT count(*) FROM child", !after) (1, 0)))

let () = Test.case "a statement with a time limit" (fun () ->
  with_db (fun db ->
      let endless = "WITH RECURSIVE c(x) AS (SELECT 1 UNION ALL SELECT x + 1 FROM c) SELECT count(*) FROM c" in
      let t0 = Unix.gettimeofday () in
      Test.check "it is stopped" (match S.limited db 0.2 (fun () -> count db endless) with _ -> false | exception S.Too_long -> true);
      Test.check "in time" (Unix.gettimeofday () -. t0 < 5.);
      Test.check "another mistake is itself" (Test.contains (said (fun () -> S.limited db 5. (fun () -> count db "SELECT nothing"))) "nothing");
      Test.same (S.limited db 5. (fun () -> count db "SELECT 5")) 5;
      (* and the limit ends with it *)
      Test.same (count db "WITH RECURSIVE c(x) AS (SELECT 1 UNION ALL SELECT x + 1 FROM c WHERE x < 3000000) SELECT count(*) FROM c") 3_000_000;
      let rows, all = S.query_first db 2 "SELECT 1 AS n UNION SELECT 2 UNION SELECT 3" [] in
      Test.same (List.map (fun r -> S.row_int r "n") rows, all) ([ 1; 2 ], 3)))

(* the app's own database is a file meanwhile *)
let in_file f =
  let dir = Filename.temp_file "lyn-db" "" in
  Sys.remove dir;
  Unix.mkdir dir 0o700;
  let file = Filename.concat dir "deep/app.sqlite" and opened = !Sql.opened and known = !Sql.known in
  Sql.opened := None;
  Sql.known := [];
  Hashtbl.replace C.file "DATABASE" file;
  Fun.protect (fun () -> f file) ~finally:(fun () ->
      Option.iter S.close !Sql.opened;
      Sql.opened := opened;
      Sql.known := known;
      Hashtbl.remove C.file "DATABASE";
      List.iter (fun e -> try Sys.remove (file ^ e) with Sys_error _ -> ()) [ ""; "-wal"; "-shm"; ".old"; ".old-wal"; ".old-shm" ];
      Unix.rmdir (Filename.dirname file);
      Unix.rmdir dir)

let () = Test.case "the file is replaced in the middle of a transaction: it ends where it began, and the next one is in the new file" (fun () ->
  in_file (fun file ->
      Sql.batch "CREATE TABLE t (n INTEGER)";
      Sql.transaction (fun () ->
          ignore (Sql.run "INSERT INTO t VALUES (1)" []);
          Sys.rename file (file ^ ".old");
          ignore (Sql.run "INSERT INTO t VALUES (2)" []);
          Test.same (Sql.count "SELECT count(*) FROM t" []) 2);
      Test.same (Sql.has_table "t") false;
      Sql.batch "CREATE TABLE u (n INTEGER)";
      Test.same (Sys.file_exists file, Sql.tables ()) (true, [ "u" ]);
      (* who only looks makes nothing *)
      Sql.looking ~apart:true (fun () -> Test.check "query_only" (said (fun () -> ignore (Sql.run "INSERT INTO u VALUES (1)" [])) <> "");
        Test.same (Sql.count "SELECT count(*) FROM u" []) 0;
        Test.check "it is the one way" (Sql.only_looking ()));
      Test.same (Sql.only_looking ()) false))

let () = Test.case "what fails at the opening fails at each question, until it is mended" (fun () ->
  in_file (fun _ ->
      let before = !Sql.on_open and tried = ref 0 in
      Fun.protect ~finally:(fun () -> Sql.on_open := before) (fun () ->
          Sql.on_open := (fun () -> incr tried; Sql.batch "CREATE TABLE IF NOT EXISTS half (n)"; if !tried < 3 then failwith "001.sql: no");
          let ask () = said (fun () -> ignore (Sql.count "SELECT count(*) FROM half" [])) in
          let said = List.init 4 (fun _ -> ()) |> List.map ask in
          Test.same said [ "001.sql: no"; "001.sql: no"; ""; "" ];
          Test.same !tried 3)))

let () = Test.case "asking which migrations there are makes no table" (fun () ->
  in_file (fun _ ->
      let dir = !Lyn.Migrator.dir in
      Fun.protect ~finally:(fun () -> Lyn.Migrator.dir := dir) (fun () ->
          Lyn.Migrator.dir := "no-such-folder";
          Sql.batch "CREATE TABLE t (n)";
          Test.same (Lyn.Migrator.status (), Lyn.Migrator.ran (), Lyn.Migrator.last_batch ()) (Json.Arr [], [], 0);
          Test.same (Sql.tables ()) [ "t" ])))

let () = Test.case "the file that DATABASE means" (fun () ->
  let of_ s = match Sql.file_of "DATABASE" s with p -> p | exception Failure m -> "! " ^ m in
  List.iter (fun (s, want) -> Test.same_text (of_ s) want)
    [ ("app.sqlite", "app.sqlite"); (" /srv/a b.db ", "/srv/a b.db"); (":memory:", ":memory:"); ("sqlite::memory:", ":memory:"); ("sqlite:a.db", "a.db"); ("SQLITE3:a.db", "a.db");
      ("sqlite:///srv/a.db", "/srv/a.db"); ("sqlite://a.db", "a.db"); ("file:a%20b.db", "a b.db"); ("file:///srv/a+b.db", "/srv/a+b.db"); ("C:/shop.db", "C:/shop.db"); ("a?b.db", "a?b.db") ];
  List.iter (fun (s, want) -> let m = of_ s in Test.check (s ^ ": " ^ m) (String.starts_with ~prefix:"! DATABASE" m && Test.contains m want && Test.contains m "give the path of the SQLite file" && not (Test.contains m "pass")))
    [ ("mysql://me:pass@h/x", "an address of mysql"); ("postgres+unix://pass", "postgres+unix"); ("db2://pass", "an address of db2"); ("sqlite:a.db?mode=ro", "options"); ("file:a.db#x", "options"); ("file:", "no file"); ("sqlite://", "no file") ])

let () = Test.case ".env: quotes, comments, line ends and bytes" (fun () ->
  Test.same (C.parse ".env" "A=1\r\nB = two words \rexport C=x\n#D=1\nnot a setting\n=x\nE=\nF=a#b # c\nG=#abc\nH='#x' # y\nI=\"a'b\"\nJ=\"\"\nK=a=b\nL='a\\nb'\nexport\tM=1\n")
    [ ("A", "1"); ("B", "two words"); ("C", "x"); ("E", ""); ("F", "a#b"); ("G", "#abc"); ("H", "#x"); ("I", "a'b"); ("J", ""); ("K", "a=b"); ("L", "a\\nb"); ("M", "1") ];
  Test.same (C.parse ".env" "N=caf\xe9\nO=caf\xc3\xa9") [ ("N", "caf\xc3\xa9"); ("O", "caf\xc3\xa9") ];
  Test.same_text (C.decode ".env" "\xEF\xBB\xBFA=1") "A=1";
  List.iter (fun s -> Test.check "UTF-16" (Test.contains (said (fun () -> C.decode ".env" s)) ".env isn't a text in UTF-8")) [ "\xFF\xFEA\000"; "\xFE\xFF\000A"; "A\000=" ];
  List.iter (fun (s, want) -> let m = said (fun () -> C.parse "x/.env" s) in Test.same_text m ("x/.env, line 2: P can't be read, " ^ want))
    [ ("A=1\nP='s3cret", "its quote isn't closed"); ("A=1\nP=\"s3cret\"more", "there is more behind its closing quote") ])

let () = Test.case "LYN_ENV: the names that are known, and what others mean" (fun () ->
  (* (lyno test sets LYN_ENV, and the environment wins over .env) *)
  let quiet = !Lyn.Log.quiet and before = Option.value ~default:"" (Sys.getenv_opt "LYN_ENV") and unread = !C.unread in
  Fun.protect ~finally:(fun () -> Lyn.Log.quiet := quiet; C.unread := unread; Unix.putenv "LYN_ENV" before) (fun () ->
      Lyn.Log.quiet := true;
      let means v = Unix.putenv "LYN_ENV" v; C.env () in
      List.iter (fun (v, want) -> Test.same_text (v ^ " " ^ means v) (v ^ " " ^ want))
        [ ("production", "production"); ("PROD", "production"); (" prod ", "production"); ("development", "development"); ("dev", "development"); ("Local", "development"); ("test", "test"); ("testing", "test"); ("staging", "production"); ("prodution", "production"); ("0", "production") ];
      Test.same_text (means "") !C.fallback;
      (* a .env that is there and couldn't be read may have said production *)
      C.unread := true;
      Test.same (List.map means [ ""; "development"; "production" ]) [ "production"; "production"; "production" ]))

(* ---- a file that is replaced while others wait, and Lyn's own tables in the new one ---- *)

let () = Test.case "who waits for the database while its file is replaced goes to the new one" (fun () ->
  List.iter (fun ask ->
      in_file (fun file ->
          Sql.batch "CREATE TABLE t (n INTEGER)";
          let holds = Atomic.make false in
          let t = Thread.create (fun () ->
              Sql.transaction (fun () ->
                  ignore (Sql.run "INSERT INTO t VALUES (1)" []);
                  Atomic.set holds true;
                  Thread.delay 0.3;
                  Sys.rename file (file ^ ".old");
                  Thread.delay 0.1)) () in
          while not (Atomic.get holds) do Thread.delay 0.01 done;
          (* it has the connection to the old file in its hand, and gets its turn when that file has gone *)
          Test.same (ask ()) false;
          Thread.join t;
          Test.same (Sys.file_exists file) true))
    [ (fun () -> Sql.has_table "t"); (fun () -> Sql.transaction (fun () -> Sql.has_table "t")) ])

let () = Test.case "Lyn's own tables are made in the new file too" (fun () ->
  let module Q = Lyn.Queue in
  let ready = !Q.ready and me = !Q.me in
  Q.ready := false;
  Q.register "inside moved" ~queue:"inside" ~tries:1 ignore;
  Fun.protect ~finally:(fun () -> Q.ready := ready; Q.me := me; Hashtbl.remove Q.defs "inside moved") (fun () ->
      in_file (fun file ->
          Test.same (Q.push { name = "inside moved"; args = [] }) 1;
          Test.same (List.length (Q.recent 5)) 1;
          Sys.rename file (file ^ ".old");
          Test.same (List.length (Q.recent 5)) 0;
          Test.same (Q.push { name = "inside moved"; args = [] }) 1;
          (* where the programs' numbers can't be kept, one still has its own, and takes no other for alive *)
          Unix.mkdir (file ^ "-jobs") 0o700;
          Fun.protect ~finally:(fun () -> Unix.rmdir (file ^ "-jobs")) (fun () ->
              Q.me := None;
              let n = Q.my_number () in
              Test.same (n > 0, Q.lives n, Q.lives (n + 1), Q.lives 0) (true, true, false, false)))))

(* ---- a file that is no database: who is signed in can't be read ---- *)

let in_junk f =
  in_file (fun file ->
      Unix.mkdir (Filename.dirname file) 0o700;
      Out_channel.with_open_bin file (fun oc -> output_string oc (String.make 4096 'x'));
      let quiet = !Lyn.Log.quiet in
      Lyn.Log.quiet := true;
      Fun.protect ~finally:(fun () -> Lyn.Log.quiet := quiet) f)

module K = Lyn.Console
module H = Lyn.Http

let () = Test.case "the Admin Console while its accounts can't be read: closed, without the driver's words" (fun () ->
  let guard = !Lyn.Admin.guard in
  let ask ?(accept = "text/html") ?(meth = "GET") ?(body = "") ?(cookie = "") p =
    let r = H.Request.make ~peer:"127.0.0.1" ~body ~headers:([ ("Host", "localhost"); ("X-Lyn-Admin", "1"); ("Accept", accept); ("Content-Type", "application/json") ] @ if cookie = "" then [] else [ ("Cookie", cookie) ]) meth ("/_lyn/admin" ^ p) in
    let a = Lyn.Ctx.run (fun _ -> Lyn.Request.Slot.set r; K.handle r) in
    (a.status, if Test.contains a.body "not a database" then "the driver's words" else if Test.contains a.body "The Admin Console stays closed" then "closed" else if Test.contains a.body "rejected by the configured admin guard" then "guard" else "") in
  in_junk (fun () ->
      Fun.protect ~finally:(fun () -> Lyn.Admin.guard := guard) (fun () ->
          Lyn.Admin.guard := None;
          Test.same (ask "", ask "/login", ask ~accept:"application/json" "", ask "/api/schema") ((403, "closed"), (403, "closed"), (503, "closed"), (503, "closed"));
          Test.same (ask ~meth:"POST" ~body:{|{"email":"a@b.c","password":"x"}|} "/api/login") (503, "closed");
          (* a cookie, invented or not, opens nothing: also when there is another way in, and whose it is can't be read *)
          let made_up name = name ^ "=" ^ String.make 43 'a' in
          let cookies = [ made_up Auth.cookie; made_up K.cookie; made_up Auth.cookie ^ "; " ^ made_up K.cookie ] in
          List.iter (fun cookie -> Test.same (ask ~cookie "", ask ~cookie "/api/schema") ((403, "closed"), (503, "closed"))) cookies;
          Hashtbl.replace C.file "LYN_ADMIN_PASSWORD" "pw";
          Fun.protect ~finally:(fun () -> Hashtbl.remove C.file "LYN_ADMIN_PASSWORD") (fun () ->
              Test.same (fst (ask "/api/schema"), fst (ask "/login")) (401, 200);
              List.iter (fun cookie -> let s, _ = ask ~cookie "/api/schema" in Test.check (Printf.sprintf "%s: %d" cookie s) (s = 401 || s = 503)) cookies);
          (* a guard that needs the database, and one that doesn't *)
          Lyn.Admin.guard := Some (fun _ -> Sql.count "SELECT count(*) FROM users" [] > 0);
          Test.same (ask "", ask "/api/schema") ((403, "closed"), (503, "closed"));
          Lyn.Admin.guard := Some (fun _ -> true);
          Test.same (fst (ask ""), fst (ask "/api/schema")) (200, 200)));
  (* one that fails for a reason of its own refuses *)
  let quiet = !Lyn.Log.quiet in
  Lyn.Log.quiet := true;
  Lyn.Admin.guard := Some (fun _ -> failwith "broke");
  Fun.protect ~finally:(fun () -> Lyn.Admin.guard := guard; Lyn.Log.quiet := quiet) (fun () ->
      Test.same (ask "", fst (ask "/api/schema")) ((403, "guard"), 403)))

let () = Test.case "what is shown for who is signed in, while that can't be read: as to nobody, once a request" (fun () ->
  let asked = ref 0 in
  let show () = Auth.shown ~missing:"nobody" (fun () -> incr asked; string_of_int (Sql.count "SELECT count(*) FROM users" [])) in
  let request f = Lyn.Ctx.run (fun _ -> Lyn.Request.Slot.set (H.Request.make "GET" "/"); f ()) in
  in_junk (fun () ->
      Test.same (request (fun () -> let a = show () in let b = show () in (a, b, Auth.missing ()))) ("nobody", "nobody", true);
      Test.same !asked 1;
      (* who is known already stays who they are *)
      Test.same (request (fun () -> Auth.Slot.set (Some (Auth.user ~id:"1" ~name:"Ann" ~role:"boss" ())); let a = show () in (a, Auth.missing ()))) ("nobody", false);
      Test.check "a guard isn't passed" (match request (fun () -> Auth.need_user ()) with _ -> false | exception _ -> true));
  (* another mistake is one *)
  Test.same (said (fun () -> request (fun () -> Auth.shown ~missing:"nobody" (fun () -> failwith "a bug")))) "a bug")

let () = Test.case "a session says when it was last used, but not because somebody looks at Studio" (fun () ->
  let ready = !Auth.ready in
  Auth.ready := false;
  Fun.protect ~finally:(fun () -> Auth.ready := ready) (fun () ->
      in_file (fun _ ->
          Auth.tables ();
          let t = String.make 40 'k' and before = Auth.now () - 300 in
          let hash = `Text (Lyn.Crypto.sha256_hex t) in
          ignore (Sql.run "INSERT INTO lyn_sessions (hash, user, created, seen) VALUES (?, '1', ?, ?)" [ hash; `Int before; `Int before ]);
          let r = H.Request.make ~headers:[ ("Cookie", Auth.cookie ^ "=" ^ t) ] "GET" "/" in
          let seen () = Sql.count "SELECT seen FROM lyn_sessions" [] in
          Test.same (Option.map snd (Sql.looking ~apart:true (fun () -> Auth.session r))) (Some "1");
          Test.same (seen ()) before;
          Test.same (Option.map snd (Auth.session r)) (Some "1");
          Test.check "now" (seen () > before + 200))))

let () = Test.case "an app whose accounts fail to be found while the database is fine: the Admin Console stays closed" (fun () ->
  let ready = !Auth.ready and finder = !Auth.finder and quiet = !Lyn.Log.quiet in
  Auth.ready := false;
  Fun.protect ~finally:(fun () -> Auth.ready := ready; Auth.finder := finder; Lyn.Log.quiet := quiet) (fun () ->
      in_file (fun _ ->
          Lyn.Log.quiet := true;
          Auth.tables ();
          let t = String.make 40 's' and n = Auth.now () in
          ignore (Sql.run "INSERT INTO lyn_sessions (hash, user, created, seen) VALUES (?, '1', ?, ?)" [ `Text (Lyn.Crypto.sha256_hex t); `Int n; `Int n ]);
          let ask p =
            let r = H.Request.make ~headers:[ ("Host", "localhost"); ("X-Lyn-Admin", "1"); ("Cookie", Auth.cookie ^ "=" ^ t) ] "GET" ("/_lyn/admin" ^ p) in
            let a = Lyn.Ctx.run (fun _ -> Lyn.Request.Slot.set r; K.access_error r ~api:(p <> "")) in
            match a with Some a -> (a.H.Response.status, Test.contains a.body "a bug") | None -> (200, false) in
          Auth.finder := Some (fun _ -> failwith "a bug at postgres://me:pw@h");
          Test.same (ask "", ask "/api/schema") ((403, false), (503, false));
          (* the same session, when they are found *)
          Auth.finder := Some (fun id -> Some (Auth.user ~id ~name:"Ann" ~role:"admin" ()));
          Test.same (ask "", ask "/api/schema") ((200, false), (200, false)))))

let () = Test.case "an authenticator that needs no database lets its administrators in while that is down" (fun () ->
  let finder = !Auth.finder and kept = !K.kept in
  Fun.protect ~finally:(fun () -> Lyn.Admin.authenticator := None; Auth.finder := finder; K.kept := kept) (fun () ->
      in_junk (fun () ->
          let ann = Auth.user ~id:"1" ~name:"Ann" ~role:"admin" () in
          Lyn.Admin.authenticate (fun ~email ~password -> if email = "ann" && password = "right" then Some ann else None);
          Auth.finder := Some (fun _ -> ignore (Sql.count "SELECT count(*) FROM users" []); None);
          let sign_in password =
            Lyn.Ctx.run (fun c ->
                let a = K.api_login (H.Request.make ~peer:"10.66.0.1" ~body:(Json.to_string (Obj [ ("email", Str "ann"); ("password", Str password) ])) "POST" "/_lyn/admin/api/login") in
                (a.status, List.find_map (fun (k, v) -> if k = "Set-Cookie" && String.starts_with ~prefix:(K.cookie ^ "=") v then Some (List.hd (String.split_on_char ';' v)) else None) c.headers)) in
          Test.same (sign_in "wrong") (401, None);
          let status, cookie = sign_in "right" in
          Test.same (status, cookie <> None) (200, true);
          let r () = H.Request.make ~headers:[ ("Cookie", Option.get cookie) ] "GET" "/_lyn/admin" in
          (* the account can't be looked up now: who signed in stays who they were *)
          let who () = Option.map (fun (u : Auth.user) -> (u.name, u.role)) (Option.bind (K.session (r ())) K.user_of) in
          Test.same (who (), who ()) (Some ("Ann", "admin"), Some ("Ann", "admin"));
          (* and with no authenticator any more, nobody can say whose session it is: it lets nobody in *)
          Lyn.Admin.authenticator := None;
          Test.same (match who () with w -> w | exception _ -> None) None)))

let () = Test.case "LYN_ADMIN_PASSWORD while the database is down: signed in, until the password changes" (fun () ->
  let kept = !K.kept in
  let password p = Hashtbl.replace C.file "LYN_ADMIN_PASSWORD" p in
  Fun.protect ~finally:(fun () -> Hashtbl.remove C.file "LYN_ADMIN_PASSWORD"; K.kept := kept) (fun () ->
      in_junk (fun () ->
          password "one";
          let cookie =
            Lyn.Ctx.run (fun c ->
                Test.same (K.api_login (H.Request.make ~peer:"10.66.0.2" ~body:{|{"email":"admin","password":"one"}|} "POST" "/_lyn/admin/api/login")).status 200;
                List.find_map (fun (k, v) -> if k = "Set-Cookie" && String.starts_with ~prefix:(K.cookie ^ "=") v then Some (List.hd (String.split_on_char ';' v)) else None) c.headers) in
          let there () = K.session (H.Request.make ~headers:[ ("Cookie", Option.get cookie) ] "GET" "/_lyn/admin") <> None in
          Test.same (there ()) true;
          password "two";
          Test.same (there ()) false;
          (* for good: the old password again doesn't bring it back *)
          password "one";
          Test.same (match there () with t -> t | exception _ -> false) false)))

let () = Test.case "looking at a database in memory, which has no file" (fun () ->
  Test.same (Sql.path ()) ":memory:";
  Test.same (Sql.looking ~apart:true (fun () -> (Sql.count "SELECT 41 + 1" [], Sql.only_looking ()))) (42, false))

let () = Test.case "Studio's SQL Runner stops what takes too long, a read and a write" (fun () ->
  let limit = !Lyn.Studio.query_seconds in
  Lyn.Studio.query_seconds := 0.3;
  Fun.protect ~finally:(fun () -> Lyn.Studio.query_seconds := limit) (fun () ->
      in_file (fun _ ->
          Sql.batch "CREATE TABLE t (n INTEGER)";
          let endless = "WITH RECURSIVE c(x) AS (SELECT 1 UNION ALL SELECT x + 1 FROM c) SELECT x FROM c" in
          let q sql =
            let body = Json.to_string (Obj [ ("sql", Str sql); ("allowWrite", Bool true) ]) in
            (Lyn.Studio.handle (H.Request.make ~peer:"127.0.0.1" ~body ~headers:[ ("Host", "localhost"); ("X-Lyn-Studio", "1") ] "POST" "/_lyn/studio/api/db/query")).status in
          Test.same (List.map q [ endless; "INSERT INTO t " ^ endless; "BEGIN; INSERT INTO t " ^ endless; "INSERT INTO t VALUES (7)" ]) [ 422; 422; 422; 200 ];
          Test.same (Sql.count "SELECT count(*) FROM t" []) 1)))
