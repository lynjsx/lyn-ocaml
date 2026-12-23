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
  (* bytes that aren't text grow as they are made text: more than fits, though there were fewer *)
  Test.same (M.start 4 "\xff\xff", M.start 6 "\xff\xff") (("\u{FFFD}…", true), ("\u{FFFD}\u{FFFD}", false));
  Test.same (List.map P.redact_json [ {|"token": 12 |}; {|"token":12"|}; {|"token":tr[|} ]) [ {|"token": |} ^ m ^ " "; {|"token":|} ^ m ^ {|"|}; {|"token":|} ^ m ^ "[" ];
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

let () = Test.case "a mail's long lines" (fun () ->
  let w n = List.map String.length (String.split_on_char '\n' (Lyn.Mail.wrap (String.make n 'a'))) in
  Test.same (List.map w [ 0; 1; 76; 77; 152; 153 ]) [ [ 0 ]; [ 1 ]; [ 76 ]; [ 76; 1 ]; [ 76; 76 ]; [ 76; 76; 1 ] ])

let () = Test.case "a job that leaves a transaction open has failed, and what it wrote is gone" (fun () ->
  let module Q = Lyn.Queue in
  Q.register "inside leaves" ~queue:"inside" ~tries:1 (fun _ -> Sql.batch "BEGIN"; Sql.batch "CREATE TABLE inside_left (a)");
  Q.register "inside odd" ~queue:"inside" ~tries:1 (fun _ -> raise Not_found);
  Fun.protect ~finally:(fun () -> List.iter (Hashtbl.remove Q.defs) [ "inside leaves"; "inside odd" ]) (fun () ->
      let run name = let id = Q.push { name; args = [] } in ignore (Q.work_one ~queues:[ "inside" ] ()); let e = Option.get (Q.find id) in ignore (Q.forget_id (string_of_int id)); (e.status, e.error) in
      Test.same (run "inside leaves") ("failed", "It left a transaction open: what it wrote in it was rolled back");
      Test.same (Lyn.Sql.has_table "inside_left") false;
      Test.same (run "inside odd") ("failed", "Not_found")))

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
