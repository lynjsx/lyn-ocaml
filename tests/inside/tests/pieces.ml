(* The small parts at their edges: the users table as accounts, the CRUD generator's own checks, calls to other
   services that answer badly, middlewares without a name, CSV, the profiler's file and its failures, a query tracer
   that fails, component names *)

module H = Lyn.Http

let () = Test.case "the users table as accounts: without an id column, and a name that can't be a table" (fun () ->
  Sql.batch "CREATE TABLE users (email TEXT, role TEXT)";
  Fun.protect ~finally:(fun () -> Sql.batch "DROP TABLE users") (fun () ->
      Test.same (Auth.table_accounts 10) [];
      Test.same (Auth.columns "users", Auth.columns "no'such") ([ "email"; "role" ], []));
  let opened = !Sql.opened in
  Sql.opened := None;
  Fun.protect ~finally:(fun () -> Sql.opened := opened) (fun () -> Test.same (Auth.columns "users") []))

let () = Test.case "the CRUD generator checks what it is given, and makes a form with no fields" (fun () ->
  let refused f = match f () with _ -> "" | exception Failure m -> m in
  let source ?(table = "notes") fields = Lyn.Crud.page ~file:"ui/pages/notes.lyno" ~table ~component:"Notes" ~fields:(List.map Lyn.Crud.new_field fields) ~virtual_:false ~access:Everybody ~made:"" ~left:[] in
  Test.same (refused (fun () -> source ~table:"9notes" [])) {|"9notes" isn't a name for a table|};
  Test.same (refused (fun () -> source [ ("Title", "string") ]), refused (fun () -> source [ ("_", "string") ])) ({|"Title" isn't a field name|}, {|"_" isn't a field name|});
  Test.same (refused (fun () -> source [ ("title", "blob") ])) {|title: "blob" isn't a type|};
  Test.check "only an id" (Test.contains (source [ ("id", "int") ]) {|INSERT INTO \"notes\" DEFAULT VALUES|});
  Test.same (Lyn.Crud.table_name "Item_") "item_")

(* a server that answers each connection with the next of these, as they are *)
let answering texts =
  let s = Unix.socket ~cloexec:true PF_INET SOCK_STREAM 0 in
  Unix.setsockopt s SO_REUSEADDR true;
  Unix.bind s (ADDR_INET (Unix.inet_addr_loopback, 0));
  Unix.listen s 8;
  let port = match Unix.getsockname s with ADDR_INET (_, p) -> p | _ -> 0 in
  let serve () =
    List.iter
      (fun text ->
        let c, _ = Unix.accept ~cloexec:true s in
        let buf = Bytes.create 65536 in
        ignore (Unix.read c buf 0 65536);
        ignore (Unix.write_substring c text 0 (String.length text));
        Unix.close c)
      texts;
    Unix.close s
  in
  (port, Thread.create serve ())

let () = Test.case "another service that answers badly, or can't be found" (fun () ->
  let module M = Lyn.Mesh in
  Test.check "an address" (match M.register "nowhere" " , " () with _ -> false | exception Failure m -> Test.contains m "no address");
  let port, t = answering [ "HTTP/1.1 200 OK\r\n\r\n{\"ok\":true}"; "HTTP/1.1\r\n\r\n{}"; "HTTP/1.1 abc OK\r\n\r\nnot json"; "no blank line"; "no blank line" ] in
  let service = { M.name = "other"; urls = [ Printf.sprintf "http://127.0.0.1:%d" port ]; prefixes = [ "Other." ]; timeout = 5; retries = 0 } in
  let call () = M.call service ~user:"7" (Json.Obj [ ("fn", Str "Other.f"); ("args", Arr []) ]) in
  Test.same (call ()) (200, Json.Obj [ ("ok", Bool true) ]);
  Test.same (fst (call ())) 502;
  Test.same (call ()) (502, Json.Obj [ ("ok", Bool false); ("error", Str "other didn't answer in JSON") ]);
  Test.same (call ()) (503, Json.Obj [ ("ok", Bool false); ("error", Str "other can't be reached") ]);
  Test.same (fst (M.call { service with retries = 1 } ~user:"" (Json.Obj []))) 503;
  Thread.join t;
  Test.same (M.split_url "http://billing/api") ("billing", 80, "/api");
  Test.same (fst (M.call { service with urls = [ "http://no-such-host.invalid:1" ] } ~user:"" (Json.Obj []))) 503)

let () = Test.case "a middleware without a name is named by its place" (fun () ->
  let old = !Lyn.Middleware.all in
  Fun.protect ~finally:(fun () -> Lyn.Middleware.all := old) (fun () ->
      Lyn.Middleware.use (fun next r -> next r);
      Test.same (List.rev (Lyn.Middleware.names ()) |> List.hd) (Printf.sprintf "middleware %d" (List.length old + 1))))

let () = Test.case "CSV whose last row ends in an empty cell; a panel of a view the console doesn't have" (fun () ->
  Test.same (Lyn.Admin.csv "a,b\n1,") [ [ ("a", "1"); ("b", "") ] ];
  let old = !Lyn.Admin.panels in
  Fun.protect ~finally:(fun () -> Lyn.Admin.panels := old) (fun () ->
      Lyn.Admin.register "odd.view" ~group:"g" ~title:"t" ~view:"carousel" ~permission:"p" (fun _ -> Lyn.Admin.text "");
      Test.same (List.map (fun (p : Lyn.Admin.panel) -> p.view) (List.filter (fun (p : Lyn.Admin.panel) -> p.fn = "odd.view") !Lyn.Admin.panels)) [ "custom" ]))

let () = Test.case "the profiler: a file it can't write, a request with route values, a route that fails" (fun () ->
  let module P = Lyn.Profiler in
  let file = !P.file in
  let dir = Filename.concat (Filename.get_temp_dir_name ()) (Printf.sprintf "lyn-prof-%d/there" (Unix.getpid ())) in
  Sql.mkdir dir;
  Fun.protect ~finally:(fun () -> P.file := file; (try Unix.rmdir dir; Unix.rmdir (Filename.dirname dir) with Unix.Unix_error _ -> ())) (fun () ->
      (* a folder where the file would be; a file where its folder would be *)
      P.file := dir;
      P.save ();
      P.file := "/dev/null/lyn/profiler.json";
      P.save ();
      Test.check "neither stops the app, or leaves half a file" (Sys.is_directory dir && Array.to_list (Sys.readdir (Filename.dirname dir)) = [ Filename.basename dir ]));
  let saved = !P.entries and on = !P.on in
  Fun.protect ~finally:(fun () -> P.entries := saved; P.on := on) (fun () ->
      P.on := true;
      let r = { (H.Request.make ~headers:[ ("content-type", "application/json") ] ~body:{|{"a":1}|} "POST" "/items/5") with params = [ ("id", "5") ] } in
      ignore (P.around r ~user:(fun () -> Json.Null) ~route:(fun () -> Json.Obj [ ("kind", Str "page") ]) (fun () -> H.Response.text "ok"));
      let e = List.hd !P.entries in
      Test.same (Option.bind (Json.get e "params") (fun p -> Json.get p "route")) (Some (Json.Obj [ ("id", Str "5") ]));
      let n = List.length !P.entries in
      ignore (P.around r ~user:(fun () -> Json.Null) ~route:(fun () -> failwith "no route") (fun () -> H.Response.text "ok"));
      Test.same (List.length !P.entries, Json.get (List.hd !P.entries) "route") (n + 1, Some Json.Null);
      (* a call whose body isn't JSON: an rpc, of no function *)
      ignore (Lyn.Server.handle (H.Request.make ~body:"not json" "POST" "/_lyn/rpc"));
      Test.same (Json.get (List.hd !P.entries) "route") (Some (Json.Obj [ ("kind", Str "rpc"); ("pattern", Str "/_lyn/rpc"); ("handler", Str ""); ("params", Obj []) ]))))

let () = Test.case "a database file that isn't one is an error, never an empty database: the Admin Console lets nobody in" (fun () ->
  let opened = !Sql.opened and present = !Lyn.Rbac.present in
  let file = Filename.temp_file "lyn-junk" ".sqlite" in
  Out_channel.with_open_bin file (fun oc -> output_string oc (String.make 4096 'x'));
  Sql.opened := None;
  Lyn.Rbac.present := false;
  Hashtbl.replace Lyn.Config.file "DATABASE" file;
  Fun.protect
    ~finally:(fun () ->
      Option.iter Lyn.Sqlite.close !Sql.opened;
      Sql.opened := opened;
      Lyn.Rbac.present := present;
      Hashtbl.remove Lyn.Config.file "DATABASE";
      (* (macOS's SQLite leaves the last two) *)
      List.iter (fun s -> Lyn.Remote.remove (file ^ s)) [ ""; "-wal"; "-shm" ])
    (fun () ->
      let failure f = match f () with _ -> "no failure" | exception Failure m -> m in
      let junk = "SQLite open error: file is not a database" in
      Test.same (failure (fun () -> Auth.has_table "users"), failure (fun () -> Auth.columns "users"), failure Lyn.Rbac.exists) (junk, junk, junk);
      let was = Option.value ~default:"" (Sys.getenv_opt "LYN_ENV") in
      Unix.putenv "LYN_ENV" "development";
      Fun.protect ~finally:(fun () -> Unix.putenv "LYN_ENV" was) (fun () ->
          List.iter
            (fun path ->
              let r = H.Request.make ~headers:[ ("Host", "localhost"); ("X-Lyn-Admin", "1") ] "GET" ("/_lyn/admin" ^ path) in
              let a = Lyn.Ctx.run (fun _ -> Lyn.Request.Slot.set r; Lyn.Console.handle r) in
              Test.same (path, a.status, Test.contains a.body "SQLite", Test.contains a.body "can&#39;t be read" || Test.contains a.body "can't be read") (path, (if String.starts_with ~prefix:"/api" path then 503 else 403), false, true))
            [ ""; "/login"; "/api/schema"; "/api/rbac"; "/api/rbac/inspect?userId=1" ]);
      (* and once the file can be read, it is: nothing remembers that it couldn't *)
      Sys.remove file;
      Out_channel.with_open_bin file ignore;
      Test.same (Auth.has_table "users") false))

let () = Test.case "a database file that isn't there yet: nothing in it, and looking doesn't make it" (fun () ->
  let opened = !Sql.opened and present = !Lyn.Rbac.present and ready = !Auth.ready in
  let file = Filename.concat (Filename.get_temp_dir_name ()) (Printf.sprintf "lyn-none-%d/app.sqlite" (Unix.getpid ())) in
  Sql.opened := None;
  Lyn.Rbac.present := false;
  Auth.ready := false;
  Hashtbl.replace Lyn.Config.file "DATABASE" file;
  Fun.protect
    ~finally:(fun () -> Sql.opened := opened; Lyn.Rbac.present := present; Auth.ready := ready; Hashtbl.remove Lyn.Config.file "DATABASE")
    (fun () ->
      Test.same (Auth.has_table "users", Auth.columns "users", Lyn.Rbac.roles_of ~id:"1" ~role:"admin", Lyn.Rbac.groups_of "1") (false, [], [], []);
      let who headers = Lyn.Ctx.run (fun _ -> Lyn.Request.Slot.set (H.Request.make ~headers "GET" "/"); Auth.current ()) in
      Test.same (who [ ("Authorization", "Bearer " ^ String.make 40 'a') ], who [ ("Cookie", Auth.cookie ^ "=" ^ String.make 40 'a') ]) (None, None);
      Test.check "and no file" (not (Sys.file_exists file) && not (Sys.file_exists (Filename.dirname file)))))

let () = Test.case "the visitor's address behind a proxy: only proxies, or something too long to be an address, is the proxy's" (fun () ->
  Hashtbl.replace Lyn.Config.file "TRUSTED_PROXIES" "10.0.0.1,10.0.0.2";
  Fun.protect ~finally:(fun () -> Hashtbl.remove Lyn.Config.file "TRUSTED_PROXIES") (fun () ->
      let ip xff = H.Request.ip (H.Request.make ~peer:"10.0.0.1" ~headers:[ ("X-Forwarded-For", xff) ] "GET" "/") in
      Test.same (List.map ip [ "203.0.113.5, 10.0.0.2"; "10.0.0.2, 10.0.0.1"; ", "; String.make 46 'a' ]) [ "203.0.113.5"; "10.0.0.1"; "10.0.0.1"; "10.0.0.1" ];
      Test.same (H.Request.ip (H.Request.make ~peer:"10.0.0.1" "GET" "/")) "10.0.0.1"))

let () = Test.case "a query tracer that fails doesn't fail the query; component names with a prime" (fun () ->
  let saved = !Sql.trace in
  Sql.trace := Some (fun _ _ _ _ -> failwith "tracer");
  Fun.protect ~finally:(fun () -> Sql.trace := saved) (fun () -> Test.same (Sql.count "SELECT 2" []) 2);
  Test.same (Lyn.Ui_kit.components_in "let Card' () = <p />\nlet Card2_x () = <p />\nlet lower () = 1\nlet ") [ "Card'"; "Card2_x" ])

let () = Test.case "a rollback that fails doesn't take the place of the error before it" (fun () ->
  let db = Lyn.Sqlite.open_memory () in
  let run sql = ignore (Lyn.Sqlite.execute db sql []) in
  let said f = match f () with () -> "nothing" | exception Failure m -> m in
  run "CREATE TABLE t (a INTEGER)";
  (* the database did it already, as after a full disk *)
  let lost () = Lyn.Sqlite.transaction db (fun () -> run "INSERT INTO t VALUES (1)"; Lyn.Sqlite.roll_back db; failwith "the disk is full") in
  Test.same_text (said lost) "the disk is full";
  Test.same_text (said (fun () -> Lyn.Sqlite.transaction db lost)) "the disk is full";
  (* and a transaction can begin again *)
  Lyn.Sqlite.transaction db (fun () -> Lyn.Sqlite.transaction db (fun () -> run "INSERT INTO t VALUES (2)"));
  Test.same (List.length (Lyn.Sqlite.query db "SELECT a FROM t" [])) 1)

let () = Test.case "Run now of a task that takes longer than Studio waits: it goes on, once" (fun () ->
  let module S = Lyn.Schedule in
  let go = ref false and ran = ref 0 in
  let before = !S.tasks in
  S.add "inside slow" "0 0 1 1 *" (fun () -> while not !go do Thread.delay 0.01 done; incr ran);
  Fun.protect ~finally:(fun () -> go := true; S.tasks := before) (fun () ->
      let t = List.find (fun (t : S.task) -> t.name = "inside slow") !S.tasks in
      let x = S.run_now ~wait:0.05 t in
      Test.same (x.status, x.ms, x.error) ("running", None, None);
      Test.same (S.run_now ~wait:0.05 t).status "skipped";
      go := true;
      (* its end frees it *)
      let rec again n = match S.run_now t with { status = "skipped"; _ } when n > 0 -> Thread.delay 0.02; again (n - 1) | x -> x.status in
      Test.same_text (again 200) "ran";
      Test.same !ran 2))

let () = Test.case "the host that is asked for, all of it" (fun () ->
  let module V = Lyn.Server in
  Test.same (List.map V.host_name [ "localhost:80"; "[::1]:80"; "[::1]"; "::1"; "shop.example"; "" ]) [ "localhost"; "[::1]"; "[::1]"; "::1"; "shop.example"; "" ];
  Test.same (List.filter (fun h -> V.local_name (V.host_name h)) [ "localhost:80@evil.example"; "[::1].evil.example"; "[::1]evil"; "localhost:x.evil.example"; "evil.example"; "localhost.evil.example"; "[::1"; "a.localhost" ]) [ "a.localhost" ])

let () = Test.case "whether somebody answers at a port" (fun () ->
  let open Unix in
  let s = socket ~cloexec:true PF_INET SOCK_STREAM 0 in
  bind s (ADDR_INET (inet_addr_loopback, 0));
  let port = match getsockname s with ADDR_INET (_, p) -> p | ADDR_UNIX _ -> 0 in
  let quiet = Lyn.Server.taken inet_addr_loopback port in
  listen s 9;
  let answers = List.map (fun a -> Lyn.Server.taken a port) [ inet_addr_loopback; inet_addr_any ] in
  close s;
  Test.same_text (String.concat " " (List.map string_of_bool (quiet :: answers))) "false true true";
  (* IPv6, where this computer has it *)
  match let s = socket ~cloexec:true PF_INET6 SOCK_STREAM 0 in (try bind s (ADDR_INET (inet6_addr_loopback, 0)); listen s 9; s with e -> close s; raise e) with
  | exception Unix_error _ -> ()
  | s ->
      let port = match getsockname s with ADDR_INET (_, p) -> p | ADDR_UNIX _ -> 0 in
      let l = List.map (fun a -> Lyn.Server.taken a port) [ inet6_addr_loopback; inet6_addr_any ] in
      close s;
      Test.same l [ true; true ])

let () = Test.case "JSON's numbers, and what isn't one" (fun () ->
  let module J = Lyn.Json in
  let read s = match J.parse s with Ok (Int i) -> Int64.to_string i | Ok (Float f) -> Printf.sprintf "%h" f | Ok j -> J.to_string j | Error _ -> "wrong" in
  let all l = String.concat " " (List.map read l) in
  Test.same_text (all [ "0"; "-0"; "10"; "[0,-1]"; "9223372036854775807"; "-9223372036854775808" ]) "0 0 10 [0,-1] 9223372036854775807 -9223372036854775808";
  Test.same_text (all [ "9223372036854775808"; "0.5"; "-1.50"; "1e2"; "0E+0"; "25e-1"; "1e400" ]) "0x1p+63 0x1p-1 -0x1.8p+0 0x1.9p+6 0x0p+0 0x1.4p+1 infinity";
  let wrong = [ "01"; "-01"; "00"; "[01]"; "1."; "1.e2"; ".5"; "-"; "-.5"; "+1"; "1e"; "1e+"; "1ex"; "1.5.5"; "0x1"; "1_0"; "1 0"; "NaN"; "-Infinity" ] in
  Test.same (List.filter (fun s -> read s <> "wrong") wrong) [])

let () = Test.case "JSON's \\u: pairs, half a pair, and what isn't one" (fun () ->
  let module J = Lyn.Json in
  let read s = match J.parse ("\"" ^ s ^ "\"") with Ok (Str t) -> t | Ok _ -> "?" | Error _ -> "wrong" in
  Test.same_text (String.concat "|" (List.map read [ {|\ud83d\ude00|}; {|\ud800|}; {|\udc00x|}; {|\ud800\u0041|}; {|\ud800\ud83d\ude00|}; {|\ud800\ud800|}; {|\ud800x|}; {|\ud800\n|}; {|\u00e9|}; {|\u1_23|}; {|\u12|}; {|\uzzzz|}; {|\ud800\ue000|}; {|\ud800\u12|}; {|\udbff\udfff|} ]))
    "😀|�|�x|�A|�😀|��|�x|�\n|é|wrong|wrong|wrong|�\u{E000}|wrong|\u{10FFFF}")

let () = Test.case "what people type, with a line break after it, isn't an address, a date or one of the list" (fun () ->
  let wrong rule l = List.map (fun s -> rule s <> None) l in
  Test.same (wrong Validate.email [ "a@b.example"; "a@b.example\n"; "a@b.example\r\n"; "\na@b.example"; "a@b.example\nBcc: c@d.example"; "a@b.example " ]) [ false; true; true; true; true; true ];
  Test.same (wrong Validate.date [ "2026-12-31"; "2026-12-31\n"; "\n2026-12-31"; "2026-12-3\n"; "2026-02-29"; "2028-02-29" ]) [ false; true; true; true; true; false ];
  Test.same (wrong (Validate.one_of [ "Assam" ]) [ "Assam"; "Assam\n" ]) [ false; true ])
