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
    [ ("mysql://me:pass@h/x", "an address of mysql"); ("postgres+unix://pass", "postgres+unix"); ("sqlite:a.db?mode=ro", "options"); ("file:a.db#x", "options"); ("file:", "no file"); ("sqlite://", "no file") ])

let () = Test.case ".env: quotes, comments, line ends and bytes" (fun () ->
  Test.same (C.parse ".env" "A=1\r\nB = two words \rexport C=x\n#D=1\nnot a setting\n=x\nE=\nF=a#b # c\nG=#abc\nH='#x' # y\nI=\"a'b\"\nJ=\"\"\nK=a=b\nL='a\\nb'\nexport\tM=1\n")
    [ ("A", "1"); ("B", "two words"); ("C", "x"); ("E", ""); ("F", "a#b"); ("G", "#abc"); ("H", "#x"); ("I", "a'b"); ("J", ""); ("K", "a=b"); ("L", "a\\nb"); ("M", "1") ];
  Test.same (C.parse ".env" "N=caf\xe9\nO=caf\xc3\xa9") [ ("N", "caf\xc3\xa9"); ("O", "caf\xc3\xa9") ];
  Test.same_text (C.decode ".env" "\xEF\xBB\xBFA=1") "A=1";
  List.iter (fun s -> Test.check "UTF-16" (Test.contains (said (fun () -> C.decode ".env" s)) ".env isn't a text in UTF-8")) [ "\xFF\xFEA\000"; "\xFE\xFF\000A"; "A\000=" ];
  List.iter (fun (s, want) -> let m = said (fun () -> C.parse "x/.env" s) in Test.same_text m ("x/.env, line 2: P can't be read, " ^ want))
    [ ("A=1\nP='s3cret", "its quote isn't closed"); ("A=1\nP=\"s3cret\"more", "there is more behind its closing quote") ])

let () = Test.case "LYN_ENV: the names that are known, and what others mean" (fun () ->
  let quiet = !Lyn.Log.quiet in
  if Sys.getenv_opt "LYN_ENV" = None then
    let before = Hashtbl.find_opt C.file "LYN_ENV" in
    Fun.protect ~finally:(fun () -> Lyn.Log.quiet := quiet; match before with Some v -> Hashtbl.replace C.file "LYN_ENV" v | None -> Hashtbl.remove C.file "LYN_ENV") (fun () ->
        Lyn.Log.quiet := true;
        List.iter (fun (v, want) -> Hashtbl.replace C.file "LYN_ENV" v; Test.same_text (v ^ " " ^ C.env ()) (v ^ " " ^ want))
          [ ("production", "production"); ("PROD", "production"); (" prod ", "production"); ("development", "development"); ("dev", "development"); ("Local", "development"); ("test", "test"); ("testing", "test"); ("staging", "production"); ("prodution", "production"); ("0", "production") ]))
