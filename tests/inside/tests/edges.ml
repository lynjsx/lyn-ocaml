(* Single edges of parts whose other tests are elsewhere: a proxy's header, texts that hide secrets, more events than are
   kept, long lines of a mail, a job that leaves a transaction open, first words of SQL, problems by file *)

module H = Lyn.Http
module J = Lyn.Json
module V = Lyn.Local_visitor

let () = Test.case "a Forwarded header, piece by piece" (fun () ->
  let read v = match V.forwarded v with None -> "nothing" | Some l -> String.concat " " (List.map (fun (k, v) -> k ^ "=" ^ v) l) in
  List.iter (fun (v, want) -> Test.same_text (read v) want)
    [ ("for=127.0.0.1,for=::1", "for=127.0.0.1 for=::1"); ("for=a\t;\tHost=b", "for=a host=b"); ("for = \"a b\" ; proto=http,", "for=a b proto=http"); (",;for=a", "for=a"); ("", "");
      ("for=a\\b", "nothing"); ("for=a\"b", "nothing"); ("for", "nothing"); ("for=", "nothing"); ("=a", "nothing"); ("for=a b", "nothing"); ("for=\"a", "nothing"); ("for\\=a", "nothing") ])

let () = Test.case "names of this computer" (fun () ->
  Test.same (List.filter V.is_local_host [ "localhost"; "LOCALHOST:80"; "a-1.b_2.localhost"; ".localhost"; "a b.localhost"; "a,localhost"; "x/.localhost"; "[::1]:9"; "127.0.0.1"; "127.0.0.1.localhost"; "localhost.example"; "" ])
    [ "localhost"; "LOCALHOST:80"; "a-1.b_2.localhost"; "[::1]:9"; "127.0.0.1"; "127.0.0.1.localhost" ])

let () = Test.case "secrets at the edges of a text" (fun () ->
  let module M = Lyn.Mask in
  let module P = Lyn.Profiler in
  let h = M.hidden and m = P.mask in
  Test.same (List.map M.address [ ":secret@host"; "a:@h"; ":@h"; "@h"; "a:b:@h" ]) [ h ^ "@host"; "a:@h"; ":@h"; "@h"; h ^ "@h" ];
  Test.same (List.map M.assignments [ "password=abc def"; "password=abc,x"; "password=abc)"; "password=" ]) [ "password=" ^ h ^ " def"; "password=" ^ h ^ ",x"; "password=" ^ h ^ ")"; "password=" ];
  Test.same (List.map M.assignments [ "“password=abc” x"; "\u{A0}pwd=abc"; "épassword = 'a b'"; "my_password=abc"; "9pwd=abc" ]) [ "“password=" ^ h ^ " x"; "\u{A0}pwd=" ^ h; "épassword = " ^ h; "my_password=abc"; "9pwd=abc" ];
  (* bytes that aren't text grow as they are made text: more than fits, though there were fewer *)
  Test.same (M.start 4 "\xff\xff", M.start 6 "\xff\xff") (("\u{FFFD}…", true), ("\u{FFFD}\u{FFFD}", false));
  Test.same (List.map P.redact_json [ {|"token": 12 |}; {|"token":12"|}; {|"token":tr[|} ]) [ {|"token": |} ^ m ^ " "; {|"token":|} ^ m ^ {|"|}; {|"token":|} ^ m ^ "[" ];
  (* a quotation mark that is missing: a list's name is found all the same, and a name as an address has it *)
  Test.same (List.map P.redact_json [ {|"a":"1;"tokens":["x","y"]|}; {|{"a":"b"c":[1],"d":"e"args" : {"f":"x"}|}; {|"a":"b"c":[{"d":[1]},"e"]|}; {|"pass%77ord":"x","my%5Ftoken":[1]|}; {|"token":,"token":|} ])
    [ {|"a":"1;"tokens":[|} ^ m; {|{"a":"b"c":[1],"d":"e"args" : {|} ^ m; {|"a":"b"c":[{"d":[1]},"e"]|}; {|"pass%77ord":|} ^ m ^ {|,"my%5Ftoken":[|} ^ m; {|"token":,"token":|} ];
  Test.same (P.redact_fields {|<input name="api_token" value="abc"|}) ({|<input name="api_token" value="|} ^ m ^ {|"|});
  Test.same (List.map P.redact_fields [ {|name="token"> value="x"|}; {|name="token"<b value="x"|} ]) [ {|name="token"> value="x"|}; {|name="token"<b value="x"|} ];
  Test.same (P.redact_tokens "eyJa_b.c_d.e_f/") (m ^ "/");
  Test.same (P.headers [ ("X-Api-Token", "abc"); ("Cookie", "a=b"); ("Accept", "*/*") ]) (J.Obj [ ("X-Api-Token", Str m); ("Cookie", Str m); ("Accept", Str "*/*") ]))

let () = Test.case "a statement of more than 100,000 characters, and bytes for a column nobody knows" (fun () ->
  let module P = Lyn.Profiler in
  let q sql bindings = P.query_json (Hashtbl.create 1) { P.sql; bindings; rows = 0; ms = 0.; at = 0. } in
  let sql j = J.get_string j "sql" in
  Test.check "whole" (sql (q ("SELECT '" ^ String.make 99_991 'x' ^ "'") []) = "SELECT '" ^ String.make 99_991 'x' ^ "'");
  let long = sql (q ("SELECT '" ^ String.make 99_992 'x' ^ "'") []) in
  Test.check "cut, and it says so" (String.ends_with ~suffix:" (cut at 100,000 characters)" long && String.length long < 100_040);
  let value sql v = match J.get (q sql [ v ]) "bindings" with Some (Arr [ x ]) -> x | _ -> J.Null in
  Test.same (List.map (value "INSERT INTO t VALUES (?)") [ Lyn.Sqlite.Blob "ab"; Text "ab"; Int 1L; Null ]) [ J.Str P.mask; Str P.mask; Int 1L; Null ];
  Test.same (value "INSERT INTO t (a) VALUES (?)" (Lyn.Sqlite.Blob "ab")) (J.Str "<2 bytes>"))

let () = Test.case "more events than are kept: a page that missed some asks for all it shows" (fun () ->
  let module L = Lyn.Live in
  let first = L.now () in
  L.send "inside a";
  let a = L.now () in
  for _ = 1 to L.keep do L.send "inside b" done;
  Test.same (List.length (L.kept ()), (List.hd (L.kept ())).channel) (L.keep, "inside b");
  let ask since = L.answer (H.Request.make "GET" (Printf.sprintf "/_lyn/live?channels=%s,%s&since=%d" (L.name "inside a") (L.name "inside b") since)) in
  let has (r : H.Response.t) c = Test.contains r.body (L.name c) in
  let missed = ask first and seen = ask a in
  Test.same (has missed "inside a", has missed "inside b", has seen "inside a", has seen "inside b") (true, true, false, true))

let () = Test.case "an event's number: the clock's milliseconds or more, and each a new one" (fun () ->
  let module L = Lyn.Live in
  let clock = L.clock () in
  L.send "inside a";
  Test.check "not below the clock" (L.now () >= clock);
  for _ = 1 to 200 do L.send "inside a" done;
  let l = List.map (fun (e : L.event) -> e.id) (L.kept ()) in
  Test.same (List.hd l, l) (L.now (), List.rev (List.sort_uniq compare l)))

let () = Test.case "a page that asks with a higher number than was ever given here is told once, and after each event" (fun () ->
  let module L = Lyn.Live in
  let ask ?(since = L.now () + 60_000) tag = L.answer (H.Request.make ~headers:[ ("If-None-Match", tag) ] "GET" (Printf.sprintf "/_lyn/live?channels=%s&since=%d" (L.name "inside a") since)) in
  let tag r = Option.get (H.Response.header r "ETag") in
  let told (r : H.Response.t) = (r.status, Test.contains r.body (L.name "inside a")) in
  let first = ask "\"1\"" in
  let second = ask (tag first) in
  L.send "inside a";
  let third = ask (tag second) in
  Test.same (List.map told [ first; second; third; ask (tag third) ]) [ (200, true); (304, false); (200, true); (304, false) ];
  (* the newest tag says nothing about a number from before *)
  Test.same (told (ask ~since:(L.now () - 1) (tag third))) (200, true))

(* the time of the processor; under make coverage only whether they end *)
let soon what f =
  let t = Sys.time () in
  let x = f () in
  let took = Sys.time () -. t in
  Test.check (Printf.sprintf "%s took %.2f s" what took) (took < 1. || Sys.getenv_opt "BISECT_FILE" <> None);
  x

let () = Test.case "a file's name of a million dots, and what it is without them" (fun () ->
  let sent name =
    let body = "--b\r\nContent-Disposition: form-data; name=\"f\"; filename=\"" ^ name ^ "\"\r\n\r\nx\r\n--b--" in
    match H.Request.form (H.Request.make ~headers:[ ("Content-Type", "multipart/form-data; boundary=b") ] ~body "POST" "/") with _, [ ("f", f) ] -> f.name | _ -> "no file"
  in
  let dots = String.make 1_000_000 '.' in
  Test.same (soon "a million dots" (fun () -> List.map sent [ dots; dots ^ "tea.txt"; "a" ^ dots ])) [ "file"; "tea.txt"; "file" ];
  Test.same (List.map H.safe_name [ ""; "."; "..a"; "a."; "../.."; "../.b"; "C:\\x\\.c d"; String.make 130 'a' ^ ".txt"; "a" ^ String.make 100 '.' ^ String.make 100 'b' ]) [ "file"; "file"; "a"; "a."; "file"; "b"; "c_d"; String.make 116 'a' ^ ".txt"; String.make 100 'b' ])

let () = Test.case "headers and pages the profiler can't parse: read once, however many names are in them" (fun () ->
  let module P = Lyn.Profiler in
  let long piece = String.concat "" (List.init (400_000 / String.length piece) (fun _ -> piece)) in
  List.iter
    (fun (what, read, text) -> Test.same (soon what (fun () -> read text)) text)
    [ ("quotation marks after backslashes", P.redact_json, "\"" ^ long "\\\""); ("and then spaces", P.redact_json, "\"" ^ long "\\\"a" ^ "\"" ^ String.make 100_000 ' ' ^ "x");
      ("addresses in addresses", P.redact_pairs, long "=?,"); ("names of fields", P.redact_fields, long ";name=\"token"); ("fields in a part", P.redact_fields, long "\nname=\"token\"");
      ("halves of tokens", P.redact_tokens, long "a-eyJ"); ("other halves", P.redact_tokens, long "a-eyJ" ^ "." ^ String.make 100_000 'a') ];
  (* what is hidden in these isn't the question, only that they are read soon *)
  List.iter (fun (what, piece) -> List.iter (fun (how, read) -> ignore (soon (what ^ how) (fun () -> read (long piece)))) [ (", an address", Lyn.Mask.url); (", a text", Lyn.Mask.addresses); (", a message", Lyn.Mask.secrets) ])
    [ ("a name and an open quote", "a:\""); ("addresses in addresses", "?next=/a"); ("passwords in addresses", "http://a:b@"); ("encoded again and again", "%2525"); ("questions", "?a=?"); ("words", "a=%41 ") ];
  let list name = "{\"" ^ name ^ "\": [\"x\", 1" in
  Test.same (P.redact_json (list (String.make 200 'a')), P.redact_json (list (String.make 201 'a'))) (list (String.make 200 'a'), "{\"" ^ String.make 201 'a' ^ "\": [" ^ P.mask))

let () = Test.case "a form's fields: the first thousand, and the rest isn't looked at" (fun () ->
  Test.same (List.map H.parse_query [ ""; "&"; "a=1"; "a=1&&b&=c&d=1=2&%65=%41+b&" ]) [ []; []; [ ("a", "1") ]; [ ("a", "1"); ("b", ""); ("", "c"); ("d", "1=2"); ("e", "A b") ] ];
  let fields n = List.map snd (H.parse_query (String.concat "&" (List.init n (fun i -> "a=" ^ string_of_int i)))) in
  Test.same (List.map (fun n -> let l = fields n in (List.length l, List.nth l (List.length l - 1))) [ 999; 1000; 1001 ]) [ (999, "998"); (1000, "999"); (1000, "999") ];
  let body = String.make 10_000_000 '&' in
  let before = Gc.allocated_bytes () in
  let l = H.parse_query body in
  let took = Gc.allocated_bytes () -. before in
  Test.same l [];
  Test.check (Printf.sprintf "10 MB of & took %.0f bytes" took) (took < 1e6))

let () = Test.case "what waits for the end of a transaction: in order, thousands of them, and nothing after a rollback" (fun () ->
  let said = ref [] in
  let say i = Sql.after_commit (fun () -> said := i :: !said) in
  soon "50,000" (fun () -> Sql.transaction (fun () -> for i = 1 to 50_000 do say i done; Test.same !said []));
  Test.same (List.length !said, List.rev !said = List.init 50_000 (fun i -> i + 1)) (50_000, true);
  said := [];
  (try Sql.transaction (fun () -> say 1; failwith "no") with Failure _ -> ());
  Sql.transaction (fun () -> say 2; Sql.transaction (fun () -> say 3); say 4);
  say 5;
  Test.same (List.rev !said) [ 2; 3; 4; 5 ])

(* A sign-up that fails takes back what it wrote, and with it the tables that Lyn made for the first session *)
let () = Test.case "Lyn's own tables, made in a transaction that is taken back, are made again" (fun () ->
  let module C = Lyn.Console in
  let flags = [ Auth.ready; Auth.imp_ready; C.ready; Lyn.Mail.ready; Lyn.Queue.ready; Lyn.Schedule.ready; Lyn.Rbac.present ] in
  let opened = !Sql.opened and were = List.map ( ! ) flags and finder = !Auth.finder in
  let ann = Auth.user ~id:"1" ~name:"Ann" ~role:"boss" () in
  let task : Lyn.Schedule.task = { id = "inside t"; name = "t"; cron = "* * * * *"; at = Error ""; run = ignore } in
  Lyn.Queue.register "inside later" ~queue:"inside" ~tries:1 ignore;
  Fun.protect
    ~finally:(fun () -> Sql.opened := opened; List.iter2 ( := ) flags were; Auth.finder := finder; Hashtbl.remove Lyn.Queue.defs "inside later")
    (fun () ->
      Auth.users (fun id -> if id = "1" then Some ann else None);
      let anew () = Sql.opened := Some (Lyn.Sqlite.open_memory ()); List.iter (fun f -> f := false) flags in
      let all = [ "a sign-in", (fun () -> Auth.login ann); "a token", (fun () -> ignore (Auth.make_token ~name:"t" "1")); "a sign-in as somebody else", (fun () -> ignore (Auth.impersonate "1"));
                  "the console's sign-in", (fun () -> ignore (C.start_session (Lyn.Request.current ()) ~kind:"user" ~mark:"m" Json.Null)); "a mail", (fun () -> Mail.send ~to_:"a@b.example" ~subject:"s" "t");
                  "a job", (fun () -> ignore (Lyn.Queue.push { name = "inside later"; args = [] })); "a task", (fun () -> ignore (Lyn.Schedule.claim task 1)); "a permission", (fun () -> ignore (Lyn.Rbac.save_permission ~key:"a.b" ~label:"" ~category:"" ~description:"")) ] in
      let lyn f = (try Sql.transaction (fun () -> f (); failwith "taken back") with Failure _ -> ()) and own f = Sql.batch "BEGIN"; f (); Sql.batch "ROLLBACK" in
      let fine f = match f () with () -> "" | exception e -> Printexc.to_string e in
      List.iter
        (fun (how, taken_back) ->
          Test.same (List.filter (fun (_, m) -> m <> "") (List.map (fun (what, f) -> anew (); taken_back f; (what ^ how, fine f)) all)) [])
        [ (", in a transaction", lyn); (", in one of the app's own", own) ];
      (* asking makes none, and what is there for a moment isn't remembered *)
      anew ();
      let there () = (Auth.exist (), C.exist (), Lyn.Rbac.exists ()) in
      lyn (fun () -> List.iter (fun (_, f) -> f ()) all; Test.same (there ()) (true, true, true));
      Test.same (there (), Sql.tables ()) ((false, false, false), []);
      List.iter (fun (_, f) -> f ()) all;
      Test.same (there (), List.map ( ! ) flags) ((true, true, true), List.map (fun _ -> true) flags)))

let () = Test.case "a mail's long lines" (fun () ->
  let w n = List.map String.length (String.split_on_char '\n' (Lyn.Mail.wrap (String.make n 'a'))) in
  Test.same (List.map w [ 0; 1; 76; 77; 152; 153 ]) [ [ 0 ]; [ 1 ]; [ 76 ]; [ 76; 1 ]; [ 76; 76 ]; [ 76; 76; 1 ] ];
  Test.same (List.length (soon "2 MB" (fun () -> w 2_000_000))) 26_316)

let () = Test.case "a job that another worker takes between the look and the claim isn't taken twice" (fun () ->
  let module Q = Lyn.Queue in
  let opened = !Sql.opened and was = !Q.ready and trace = !Sql.trace and ran = ref [] in
  Q.register "inside contested" ~queue:"inside" ~tries:3 (fun _ -> ran := Q.current () :: !ran);
  Fun.protect
    ~finally:(fun () -> Sql.opened := opened; Q.ready := was; Sql.trace := trace; Hashtbl.remove Q.defs "inside contested")
    (fun () ->
      (* what runs when others comes right after each time that a job was read to be claimed; and the rows then *)
      let claims n others =
        Sql.opened := Some (Lyn.Sqlite.open_memory ()); Q.ready := false; ran := [];
        for _ = 1 to n do ignore (Q.push { name = "inside contested"; args = [] }) done;
        Sql.trace := Some (fun sql _ rows _ -> if rows = 1 && Test.contains sql "SELECT * FROM lyn_jobs WHERE status = 'waiting'" then others (Sql.count "SELECT min(id) FROM lyn_jobs WHERE status = 'waiting'" []));
        let found = Fun.protect ~finally:(fun () -> Sql.trace := trace) Q.work in
        (found, List.rev !ran, Sql.all "SELECT * FROM lyn_jobs ORDER BY id" [] (fun r -> Printf.sprintf "%s %d" (Sql.text r "status") (Sql.int r "tries"))) in
      let take id = ignore (Sql.run "UPDATE lyn_jobs SET status = 'running', tries = tries + 1, owner = 1 WHERE id = ?" [ `Int id ]) in
      let set what id = ignore (Sql.run ("UPDATE lyn_jobs SET " ^ what ^ " WHERE id = ?") [ `Int id ]) in
      Test.same (claims 2 ignore) (2, [ 1; 2 ], [ "done 1"; "done 1" ]);
      Test.same (claims 1 take) (0, [], [ "running 1" ]);
      Test.same (claims 3 (fun id -> if id = 1 then take id)) (2, [ 2; 3 ], [ "running 1"; "done 1"; "done 1" ]);
      Test.same (claims 3 take) (0, [], [ "running 1"; "running 1"; "running 1" ]);
      Test.same (claims 1 (set "due = due + 60")) (0, [], [ "waiting 0" ]);
      Test.same (claims 1 (fun id -> ignore (Sql.run "DELETE FROM lyn_jobs WHERE id = ?" [ `Int id ]))) (0, [], []);
      (* others are always faster: it gives up, and looks again later *)
      let n, ids, _ = claims 101 (fun id -> if id <= 100 then take id) in
      Test.same (n, ids) (0, [])))

let () = Test.case "a job that leaves a transaction open has failed, and what it wrote is gone" (fun () ->
  let module Q = Lyn.Queue in
  Q.register "inside leaves" ~queue:"inside" ~tries:1 (fun _ -> Sql.batch "BEGIN"; Sql.batch "CREATE TABLE inside_left (a)");
  Q.register "inside odd" ~queue:"inside" ~tries:1 (fun _ -> raise Not_found);
  Q.register "inside refuses" ~queue:"inside" ~tries:1 (fun _ -> refuse "Order 7 is paid already");
  Q.register "inside denied" ~queue:"inside" ~tries:1 (fun _ -> raise (Lyn.Fail.Denied (403, "Only the owner may do this")));
  Q.register "inside wrong" ~queue:"inside" ~tries:1 (fun _ -> raise (Lyn.Codec.Wrong "a number was expected"));
  Q.register "inside again" ~queue:"inside" ~tries:2 (fun _ -> failwith "no answer from redis://app:PW@h");
  let names = [ "inside denied"; "inside wrong"; "inside leaves"; "inside odd"; "inside refuses"; "inside again" ] in
  Fun.protect ~finally:(fun () -> List.iter (Hashtbl.remove Q.defs) names) (fun () ->
      (* what a page reads of it, and what Studio shows *)
      let run name =
        let id = Q.push { name; args = [] } in
        ignore (Q.work_one ~queues:[ "inside" ] ());
        let e = Option.get (Q.find id) in
        let in_studio = List.find_map (fun j -> if Json.get j "id" = Some (Json.int id) then Some (Json.get_string j "error_message" ^ Json.get_string j "lastError") else None) (List.concat_map (function Json.Arr l -> l | _ -> []) [ Q.failed 50; Q.waiting 50 ]) in
        ignore (Sql.run "DELETE FROM lyn_jobs WHERE id = ?" [ `Int id ]);
        (e.status, e.error, Option.value ~default:"" in_studio) in
      Test.same (run "inside leaves") ("failed", "The job failed", "It left a transaction open: what it wrote in it was rolled back");
      Test.same (Lyn.Sql.has_table "inside_left") false;
      Test.same (run "inside odd") ("failed", "The job failed", "Not_found");
      Test.same (run "inside refuses") ("failed", "Order 7 is paid already", "Order 7 is paid already");
      Test.same (run "inside denied") ("failed", "Only the owner may do this", "Only the owner may do this");
      Test.same (run "inside wrong") ("failed", "The job failed", "a number was expected");
      Test.same (run "inside again") ("waiting", "The job failed", "no answer from redis://" ^ Lyn.Mask.hidden ^ "@h")))

let () = Test.case "a job that is done while the database is away: that is written when it is back, and it doesn't run again" (fun () ->
  let module Q = Lyn.Queue in
  let runs = ref 0 and names = [ "inside away"; "inside away and wrong" ] in
  let leave () = Sql.batch "ALTER TABLE lyn_jobs RENAME TO lyn_jobs_away" and back () = Sql.batch "DROP TABLE IF EXISTS lyn_jobs; ALTER TABLE lyn_jobs_away RENAME TO lyn_jobs" in
  Q.register "inside away" ~queue:"inside" ~tries:3 (fun _ -> incr runs; leave ());
  Q.register "inside away and wrong" ~queue:"inside" ~tries:1 (fun _ -> incr runs; leave (); failwith "no");
  let status id = Option.map (fun (e : Q.entry) -> e.status) (Q.find id) and rest () = List.map fst !Q.unwritten in
  let work () = Q.work_one ~queues:[ "inside" ] () in
  Fun.protect ~finally:(fun () -> List.iter (Hashtbl.remove Q.defs) names; Q.unwritten := []) (fun () ->
      let ends name want =
        let id = Q.push { name; args = [] } in
        let from = Unix.gettimeofday () in
        let worked = work () in
        Test.same (worked, rest ()) (true, [ id ]);
        (* the worker goes on: other work isn't held up by it *)
        Test.check "nobody waits for the database" (Unix.gettimeofday () -. from < 5.);
        (* still away, for however long: it is kept *)
        Test.check "still away" (match Q.write_rest () with () -> false | exception _ -> true);
        Test.same (rest ()) [ id ];
        back ();
        Test.same (status id) (Some "running");
        Q.take_back ();
        let again = work () in
        Test.same (again, rest (), status id) (false, [], Some want);
        ignore (Sql.run "DELETE FROM lyn_jobs WHERE id = ?" [ `Int id ]) in
      ends "inside away" "done";
      ends "inside away and wrong" "failed";
      Test.same !runs 2;
      (* a job that isn't this program's any more keeps what it says *)
      let id = Q.push { name = "inside away"; args = [] } in
      Q.settle id [ ("status", `Text "done") ];
      Test.same (status id, rest ()) (Some "waiting", []);
      ignore (Sql.run "UPDATE lyn_jobs SET status = 'running', owner = -1 WHERE id = ?" [ `Int id ]);
      Q.settle id [ ("status", `Text "done") ];
      Test.same (status id) (Some "running");
      ignore (Sql.run "DELETE FROM lyn_jobs WHERE id = ?" [ `Int id ])))

let () = Test.case "the first words of SQL, before SQLite sees them" (fun () ->
  let say s = Option.value ~default:"reads" (Lyn.Studio.not_a_read s 0) in
  let changes = "it changes the database" and none = "it has no statement" and other = "it isn't a SELECT" in
  List.iter (fun (s, want) -> Test.same_text (s ^ ": " ^ say s) (s ^ ": " ^ want))
    [ ("\t;\r\n select 1", "reads"); (";;", none); ("/* SELECT 1", none); ("-- SELECT 1", none); ("-- a\nWITH x AS (SELECT 1) SELECT 1", "reads"); ("/**/VALUES (1)", "reads");
      ("REPLACE INTO t VALUES (1)", changes); ("create table t (a)", changes); ("DROP TABLE t", changes); ("Alter TABLE t ADD b", changes); ("UPDATE t SET a = 1", changes);
      ("EXPLAIN SELECT 1", "reads"); ("EXPLAIN QUERY PLAN SELECT 1", "reads"); ("EXPLAIN QUERY SELECT 1", "reads"); ("EXPLAIN EXPLAIN SELECT 1", other); ("EXPLAIN DELETE FROM t", changes); ("EXPLAIN", none);
      ("PRAGMA foreign_keys = 0", other); ("ATTACH 'x' AS y", other); ("(SELECT 1)", other); ("'x'", other) ];
  (* and one that begins as if it read *)
  let q sql = let r = Lyn.Studio.db_query (H.Request.make ~body:(J.to_string (Obj [ ("sql", Str sql) ])) "POST" "/") in (r.status, Test.contains r.body changes) in
  Sql.batch "CREATE TABLE inside_q (a INTEGER)";
  Fun.protect ~finally:(fun () -> Sql.batch "DROP TABLE inside_q") (fun () ->
      Test.same (List.map q [ "WITH x AS (SELECT 1 AS a) INSERT INTO inside_q SELECT a FROM x"; "WITH x AS (SELECT 1 AS a) SELECT a FROM x" ]) [ (403, true); (200, false) ];
      Test.same (Sql.count "SELECT count(*) FROM inside_q" []) 0))

let () = Test.case "the problems of each file: those without one, and files that weren't read" (fun () ->
  let file = Filename.temp_file "lyn-inside" ".json" in
  let write s = Out_channel.with_open_bin file (fun oc -> output_string oc s) in
  let before = Option.value ~default:"" (Sys.getenv_opt "LYN_STUDIO_DATA") in
  Unix.putenv "LYN_STUDIO_DATA" file;
  Fun.protect ~finally:(fun () -> Unix.putenv "LYN_STUDIO_DATA" before; Sys.remove file) (fun () ->
      write {|{"files":["a.lyno","b.lyno"],"problems":[{"file":"b.lyno","severity":"warning"},{"file":"b.lyno","severity":"error"},{"file":"c.lyno","severity":"warning"},{"file":"b.lyno"},{"file":"","severity":"error"},{"severity":"error"}]}|};
      let checked () = match J.parse (Lyn.Studio.diagnostics ()).body with Ok j -> List.map (fun f -> (J.get_string f "file", J.get_int f "errors", J.get_int f "warnings")) (J.get_array j "checked") | Error _ -> [] in
      Test.same (checked ()) [ ("b.lyno", 2, 1); ("c.lyno", 0, 1); ("a.lyno", 0, 0) ];
      write {|{"problems":[{"file":"b.lyno"}]}|};
      Test.same (checked ()) []))

let () = Test.case "what Studio lists here: nothing of mail in production" (fun () ->
  let env = Option.value ~default:"" (Sys.getenv_opt "LYN_ENV") in
  let has () = List.mem "activity.mail" (Lyn.Port_info.studio_features ()) in
  Fun.protect ~finally:(fun () -> Unix.putenv "LYN_ENV" env) (fun () ->
      let l = List.map (fun e -> Unix.putenv "LYN_ENV" e; has ()) [ "development"; "production" ] in
      Test.same l [ true; false ]))

let () = Test.case "a token before there are accounts is nobody's" (fun () ->
  let exist = Lyn.Sql.has_table "lyn_tokens" in
  if not exist then
    Lyn.Ctx.run (fun _ ->
        Lyn.Request.Slot.set (H.Request.make ~headers:[ ("Authorization", "Bearer abc") ] "GET" "/");
        Test.same (Auth.current ()) None))
