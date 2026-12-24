(* The project as the library reads it, from inside: lyn.json's settings and old names, the folders of apps made
   before, the UI kit's names and bundles, the migrations' files, the queue as Studio lists it *)

module K = Lyn.Ui_kit
module M = Lyn.Migrator
module Q = Lyn.Queue

let refused f = match f () with _ -> "" | exception Failure m -> m

(* in a folder of its own, given back as it was *)
let in_tmp name f =
  let dir = Filename.concat (Filename.get_temp_dir_name ()) (Printf.sprintf "lyn-inside-%s-%d" name (Unix.getpid ())) in
  (try Unix.mkdir dir 0o755 with Unix.Unix_error (EEXIST, _, _) -> ());
  let here = Sys.getcwd () in
  Sys.chdir dir;
  Fun.protect ~finally:(fun () -> Sys.chdir here; Lyn.Remote.remove dir) (fun () -> f dir)

let write p text = Sql.mkdir (Filename.dirname p); Out_channel.with_open_bin p (fun oc -> output_string oc text)

let () = Test.case "lyn.json: the settings, and the names of before" (fun () ->
  let it = Lyn.App.it in
  let keep = (it.name, it.spa, it.database) in
  Fun.protect ~finally:(fun () -> let n, s, d = keep in it.name <- n; it.spa <- s; it.database <- d) (fun () ->
      let set j = Lyn.App.set (match Json.parse j with Ok j -> j | Error e -> failwith e) in
      set {|{"name":"Shop","navigation":"mpa"}|};
      Test.same (it.name, it.spa) ("Shop", false);
      set {|{"title":"Old","name":"id","navigation":"ssr"}|};
      Test.same (it.name, it.spa) ("Old", false);
      set {|{"title":"","name":"","navigation":"spa"}|};
      Test.same (it.name, it.spa) ("app", true);
      List.iter (fun (j, e) -> set j; Test.same it.extension e)
        [ ({|{"extension":"lml"}|}, "lml"); ({|{}|}, "lyno"); ({|{"extension":".lml"}|}, "lyno"); ({|{"extension":7}|}, "lyno"); ({|{"extension":"lyno"}|}, "lyno") ];
      set {|{"navigation":"full"}|};
      Test.same it.spa false;
      Test.same (Lyn.App.notices (Json.Obj [ ("title", Str "T") ])) [ {|lyn.json: "title" is now "name"|} ];
      Test.same (List.length (Lyn.App.notices (Json.Obj [ ("title", Str "T"); ("name", Str "n"); ("navigation", Str "full") ]))) 2;
      (* an app made before: data/app.db and data/files *)
      in_tmp "old-app" (fun _ ->
          write "data/app.db" "";
          write "data/files/x.txt" "x";
          Fun.protect ~finally:(fun () -> Lyn.Storage.default := "") @@ fun () ->
          Lyn.Storage.decide ();
          Test.same (Lyn.App.default_database (), Lyn.Storage.root ()) ("data/app.db", "data/files");
          Test.same (Lyn.App.notices (Json.Obj [])) [ "data/app.db: the database is now database/app.sqlite (or name it in lyn.json's \"database\")"; "data/files: stored files are now in storage/. This app's stay in data/files until you move them there (or set STORAGE)" ];
          Test.same (Lyn.App.notices (Json.Obj [ ("database", Str "x.db") ])) [ "data/files: stored files are now in storage/. This app's stay in data/files until you move them there (or set STORAGE)" ];
          write "database/app.sqlite" "";
          Sql.mkdir "storage";
          (* a storage/ that is there too, now or since this morning: the files are where they were *)
          Test.same (Lyn.App.default_database (), Lyn.Storage.root ()) ("database/app.sqlite", "data/files");
          Lyn.Storage.decide ();
          Test.same (Lyn.Storage.get "x.txt", List.length (Lyn.App.notices (Json.Obj []))) (Some "x", 1);
          Sys.rename "data/files" "old";
          Test.same (Lyn.Storage.root ()) "data/files";
          Lyn.Storage.decide ();
          Test.same (Lyn.Storage.root (), Lyn.App.notices (Json.Obj [])) ("storage", []))))

let () = Test.case "the UI kit: names, files, modules, bundles" (fun () ->
  Test.same (List.map K.file_name [ "DataTable"; "Card"; "HTMLView"; "x2Y"; "already_snake" ]) [ "data_table"; "card"; "htmlview"; "x2_y"; "already_snake" ];
  Test.same (List.map K.clean_name [ "card"; " Data Table! "; "x_1" ]) [ "Card"; "DataTable"; "X_1" ];
  List.iter (fun n -> Test.check n (Test.contains (refused (fun () -> K.clean_name n)) "Invalid component name")) [ "a/b"; "a\\b"; ".."; ""; "123"; "_x"; "!!!" ];
  Test.same (List.map K.module_path [ "ui/components"; "./ui/my-kit/"; "" ]) [ "Ui.Components"; "Ui.My_kit"; "" ];
  Test.same (K.components_in "let Card () = x\nlet helper = 1\nlet Card2' ?x () = y\nlet A\n  let Inner () = z\nlet") [ "Card"; "Card2'"; "A" ];
  in_tmp "kit" (fun dir ->
      write "card.lyno" "let Card () = <p>c</p>\nlet CardList () = <Card />\n";
      write "none.lyno" "let x = 1\n";
      let b = K.export ~file:"card.lyno" () in
      Test.same (Json.get_string b "name", Json.get_string b "description", Json.get_array b "components") ("Card", "Shareable Lyn UI component (Card)", [ Json.Str "Card"; Str "CardList" ]);
      let b = K.export ~file:"card.lyno" ~name:"Cards" ~version:"2" ~author:"Ann" ~description:"Two" () in
      Test.same (Json.get_string b "name", Json.get_string b "version", Json.get_string b "author", Json.get_string b "description") ("Cards", "2", "Ann", "Two");
      Test.check "a file without components" (Test.contains (refused (fun () -> K.export ~file:"none.lyno" ())) "No Lyn components found");
      let comps = Filename.concat dir "ui/components" in
      let bundle l = Json.to_string (Json.Obj l) in
      let ok = [ ("schema", Json.Str "lyn-ui/v1"); ("name", Str "Card"); ("source", Str "let Card () = <p>c</p>\n") ] in
      Test.same (Filename.basename (K.install ~force:false comps (bundle ok))) "card.lyno";
      Test.check "twice" (Test.contains (refused (fun () -> K.install ~force:false comps (bundle ok))) "already exists");
      Test.same (Filename.basename (K.install ~force:true comps (bundle (ok @ [ ("language", Str "ocaml") ])))) "card.lyno";
      List.iter
        (fun (l, m) -> Test.check m (Test.contains (refused (fun () -> K.install ~force:true comps (bundle l))) m))
        [ ([ ("schema", Json.Str "v0") ], "Unsupported UI bundle schema"); ([ ("schema", Str "lyn-ui/v1"); ("language", Str "php") ], "for Lyn's php port");
          ([ ("schema", Str "lyn-ui/v1"); ("name", Str "X"); ("source", Str "  ") ], "missing component source");
          ([ ("schema", Str "lyn-ui/v1"); ("name", Str "X"); ("source", Str "let x = 1") ], "defines no component");
          ([ ("schema", Str "lyn-ui/v1"); ("name", Str "../x"); ("source", Str "let X () = 1") ], "Invalid component name") ];
      Test.check "not JSON" (Test.contains (refused (fun () -> K.install ~force:true comps "{")) "Invalid .lyn-ui.json bundle");
      Test.check "a component that isn't in the kit" (Test.contains (refused (fun () -> K.add ~force:false comps "Nothing")) "There is no component Nothing in the kit")))

let () = Test.case "source files: their names, and where a generator writes" (fun () ->
  let module F = Lyn.Source_file in
  List.iter (fun p -> Test.check p (F.is p)) [ "ui/pages/index.lyno"; "ui/pages/index.lml"; "/a.lyno/b.lml"; "two.lyno.lml" ];
  List.iter (fun p -> Test.check p (not (F.is p))) [ "card.ml"; "card.lml.txt"; "card.lml~"; "card.LML"; "lml"; ".lml"; ".lyno"; "cardlml"; ""; "card.lyn"; "a.lml/x" ];
  in_tmp "names" (fun _ ->
      Test.same (List.map (fun ext -> F.target ~ext "ui" "card") F.extensions) [ "ui/card.lyno"; "ui/card.lml" ];
      write "ui/card.lml" "";
      Test.same (List.map (fun ext -> F.target ~ext "ui" "card") F.extensions) [ "ui/card.lml"; "ui/card.lml" ];
      (* a link counts too, also one to nowhere: nothing is written through it, nor beside it *)
      Unix.symlink "nowhere" "ui/tag.lyno";
      Test.same (F.target ~ext:"lml" "ui" "tag") "ui/tag.lyno";
      Test.check "not through a link" (Test.contains (refused (fun () -> K.write ~force:true (F.target ~ext:"lml" "ui" "tag") "x")) "is a symbolic link")))

let () = Test.case "migration files: their two halves, and what goes wrong" (fun () ->
  Test.same (M.halves "-- up\nCREATE TABLE a (id INT);\n-- down\nDROP TABLE a;") ("CREATE TABLE a (id INT);", Some "DROP TABLE a;");
  Test.same (M.halves "--UP\nx\n  --Down  \ny") ("x", Some "y");
  Test.same (M.halves "x\ny") ("x\ny", None);
  Test.same (M.halves "") ("", None);
  (* the database open first: opening it runs what is pending *)
  ignore (Sql.db ());
  in_tmp "migrations" (fun dir ->
      let before = !M.dir in
      M.dir := Filename.concat dir "migrations";
      Fun.protect ~finally:(fun () -> M.dir := before) (fun () ->
          Test.same (M.files ()) [];
          write "migrations/001_a.sql" "CREATE TABLE inside_mig_a (id INTEGER);\n-- down\nDROP TABLE inside_mig_a;\n";
          write "migrations/002_b.sql" "CREATE TABLE inside_mig_b (id INTEGER);\n";
          write "migrations/.hidden.sql" "nonsense";
          write "migrations/notes.txt" "nonsense";
          write "migrations/003_empty.sql" "-- down\n";
          Test.same (M.migrate ()) [ "001_a.sql"; "002_b.sql"; "003_empty.sql" ];
          Test.check "a batch without a down part can't be undone" (Test.contains (refused (fun () -> M.rollback ())) "002_b.sql has no `-- down` part");
          write "migrations/004_bad.sql" "CREATE TABLE (;\n-- down\n";
          Test.check "SQL that fails says its file" (Test.contains (refused (fun () -> M.migrate ())) "004_bad.sql: ");
          Sys.remove "migrations/004_bad.sql";
          write "migrations/005_c.sql" "CREATE TABLE inside_mig_c (id INTEGER);\n-- down\nDROP TABLE nowhere_at_all;\n";
          Test.same (M.migrate ()) [ "005_c.sql" ];
          Test.check "a down part that fails says its file" (Test.contains (refused (fun () -> M.rollback ())) "005_c.sql: ");
          Sys.remove "migrations/005_c.sql";
          Test.check "a file that went away" (Test.contains (refused (fun () -> M.rollback ())) "005_c.sql isn't in");
          ignore (Sql.run "DELETE FROM lyn_schema_migrations WHERE migration = '005_c.sql'" [] |> fun _ -> ());
          Sql.batch "DROP TABLE IF EXISTS inside_mig_a; DROP TABLE IF EXISTS inside_mig_b; DROP TABLE IF EXISTS inside_mig_c")))

let () = Test.case "the queue as Studio lists it" (fun () ->
  Q.tables ();
  let add status args ~progress ~note ~error =
    ignore (Sql.run "INSERT INTO lyn_jobs (queue, name, args, status, tries, due, created, progress, note, error) VALUES ('q', 'inside_job', ?, ?, 1, ?, ?, ?, ?, ?)"
      [ `Text args; `Text status; `Float (Unix.gettimeofday ()); `Int (int_of_float (Unix.time ())); `Int progress; `Text note; `Text error ])
  in
  add "waiting" "not json" ~progress:0 ~note:"" ~error:"";
  add "running" {|{"a":1}|} ~progress:50 ~note:"half" ~error:"";
  add "done" "[]" ~progress:100 ~note:"done" ~error:"";
  add "failed" "[]" ~progress:10 ~note:"" ~error:"boom";
  add "other" "[]" ~progress:1 ~note:"" ~error:"";
  (* the queue's tables go again afterwards: other tests see an app that has none *)
  Fun.protect ~finally:(fun () -> Sql.batch "DROP TABLE IF EXISTS lyn_jobs"; Q.ready := false) (fun () ->
      let w = match Q.waiting 50 with Arr l -> List.filter (fun j -> Json.get_string j "name" = "inside_job") l | _ -> [] in
      Test.same (List.map (fun j -> Json.get j "payload") w) [ Some (Json.Str "not json"); Some (Json.Obj [ ("a", Int 1L) ]) ];
      Test.same (List.map (fun j -> (Json.get j "reservedAt" = Some Json.Null, Json.get_int j "maxAttempts")) w) [ (true, 0); (false, 0) ];
      let p = match Q.progresses 50 with Arr l -> List.filter (fun j -> Json.get_string j "name" = "inside_job") l | _ -> [] in
      Test.same (List.sort compare (List.map (fun j -> Json.get_string j "status") p)) [ "completed"; "failed"; "other"; "running" ];
      Test.same (Json.get_int (Q.stats ()) "failed" >= 1, Q.work_some ~queues:[ "nowhere" ] 5) (true, 0)))
