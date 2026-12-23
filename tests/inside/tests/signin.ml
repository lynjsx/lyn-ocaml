(* The Admin Console's sign-in, from inside: LYN_ADMIN_PASSWORD (plain or hashed), a users table, an authenticator;
   sessions that end when the password, the role or the account change; the limits on attempts *)

module C = Lyn.Console
module H = Lyn.Http

let set k v = Hashtbl.replace Lyn.Config.file k v
let unset k = Hashtbl.remove Lyn.Config.file k
let peers = ref 0

(* every attempt from an address of its own, so that the limit of an address is tested only where it is meant to be *)
let login ?peer ?(cookie = "") body =
  let peer = match peer with Some p -> p | None -> incr peers; Printf.sprintf "10.9.%d.%d" (!peers / 200) (!peers mod 200) in
  try C.api_login (H.Request.make ~peer ~body ~headers:(if cookie = "" then [] else [ ("Cookie", cookie) ]) "POST" "/_lyn/admin/api/login") with C.Answer a -> a

let status (a : H.Response.t) = a.status
let error (a : H.Response.t) = match Json.parse a.body with Ok j -> Json.get_string j "error" | Error _ -> ""
let body email password = Json.to_string (Obj [ ("email", Str email); ("password", Str password) ])

(* the console's cookie the last answer set, as a Cookie header *)
let cookie () =
  match List.find_map (fun (k, v) -> if k = "Set-Cookie" && String.starts_with ~prefix:"lyn_admin=" v then Some (List.hd (String.split_on_char ';' v)) else None) (Lyn.Ctx.current ()).headers with
  | Some c -> c
  | None -> raise (Test.Wrong "no lyn_admin cookie")

let session c = C.session (H.Request.make ~headers:[ ("Cookie", c) ] "GET" "/_lyn/admin")
let kind c = match session c with Some s -> s.kind | None -> "none"

let () = Test.case "with no sign-in set up, signing in says how to set one up" (fun () ->
  Test.same (status (C.api_login (H.Request.make "GET" "/_lyn/admin/api/login"))) 405;
  Test.same (List.map (fun b -> status (login b)) [ ""; "{}"; "[1]"; "nonsense"; {|{"email":"a"}|}; {|{"password":"b"}|}; {|{"email":" ","password":"b"}|}; {|{"email":"a","password":7}|}; {|{"email":["a"],"password":"b"}|}; {|{"username":{},"password":"b"}|}; "null"; "\"a\"" ])
    [ 422; 422; 400; 400; 422; 422; 422; 422; 422; 422; 400; 400 ];
  Test.same (error (login {|{"email":"a","password":7}|}), error (login "[1]")) ("password: has to be a text", "Send a JSON object");
  let r = login (body "a@b.c" "pw") in
  Test.same (status r) 400;
  Test.check "it names the three ways" (Test.contains (error r) "LYN_ADMIN_PASSWORD" && Test.contains (error r) "users table" && Test.contains (error r) "Admin.authenticate");
  Test.same (C.login_required (), C.login_available (), C.mode ()) (false, false, "guarded"))

let () = Test.case "LYN_ADMIN_PASSWORD, and LYN_ADMIN_EMAIL or LYN_ADMIN_USER" (fun () ->
  set "LYN_ADMIN_PASSWORD" "s3cret ✓";
  set "LYN_ADMIN_EMAIL" "Boss@Example.com";
  Fun.protect ~finally:(fun () -> List.iter unset [ "LYN_ADMIN_PASSWORD"; "LYN_ADMIN_EMAIL"; "LYN_ADMIN_USER"; "LYN_ADMIN_PASSWORD_HASH" ]) (fun () ->
      Test.same (C.login_required (), C.login_available ()) (true, true);
      Test.same (status (login (body "boss@example.com" "wrong"))) 401;
      Test.same (status (login (body "someone@example.com" "s3cret ✓"))) 401;
      Test.same (status (login (body "BOSS@example.com" "s3cret ✓"))) 200;
      let c = cookie () in
      Test.same (kind c) "env";
      (match session c with
       | Some s -> (
           Test.same (Json.get_string s.who "id", Json.get_string s.who "email") ("env-admin", "Boss@Example.com");
           match C.user_of s with Some u -> Test.same (u.role, u.permissions) ("admin", [ "*" ]) | None -> raise (Test.Wrong "no user"))
       | None -> raise (Test.Wrong "no session"));
      (* a number as the email is read as text; the username field when there is no email *)
      unset "LYN_ADMIN_EMAIL";
      set "LYN_ADMIN_USER" "1234";
      Test.same (status (login {|{"email":1234,"password":"s3cret ✓"}|})) 200;
      Test.same (status (login {|{"username":"1234","password":"s3cret ✓"}|})) 200;
      Test.same (status (login {|{"email":1234.5,"password":"s3cret ✓"}|})) 401;
      (* another password signs every session of the env account out *)
      set "LYN_ADMIN_PASSWORD" "another";
      Test.same (kind c) "none";
      (* a hash instead: pbkdf2 as Crypto.hash_password makes it; one that isn't a hash lets nobody in *)
      unset "LYN_ADMIN_PASSWORD";
      set "LYN_ADMIN_PASSWORD_HASH" (Crypto.hash_password "hashed pw");
      Test.same (status (login {|{"username":"1234","password":"hashed pw"}|})) 200;
      let c = cookie () in
      Test.same (kind c) "env";
      Test.same (status (login {|{"username":"1234","password":"s3cret ✓"}|})) 401;
      set "LYN_ADMIN_PASSWORD_HASH" "not a hash";
      Test.same (status (login {|{"username":"1234","password":"not a hash"}|})) 401;
      Test.same (kind c) "none";
      (* without LYN_ADMIN_* any more, an env session ends *)
      unset "LYN_ADMIN_PASSWORD_HASH";
      set "LYN_ADMIN_PASSWORD" "back";
      Test.same (status (login {|{"username":"1234","password":"back"}|})) 200;
      let c = cookie () in
      unset "LYN_ADMIN_PASSWORD";
      unset "LYN_ADMIN_PASSWORD_HASH";
      Test.same (kind c) "none"))

let () = Test.case "a users table: email or username, an administrator's role, and the session follows the row" (fun () ->
  Sql.batch
    "CREATE TABLE users (id INTEGER PRIMARY KEY, name TEXT, email TEXT, username TEXT, password_hash TEXT, role TEXT);";
  Fun.protect ~finally:(fun () -> Sql.batch "DROP TABLE users") (fun () ->
      let add id email username pw role =
        ignore (Sql.run "INSERT INTO users VALUES (?, ?, ?, ?, ?, ?)" [ `Int id; `Text ("User " ^ string_of_int id); `Text email; `Text username; (match pw with Some p -> `Text (Auth.hash p) | None -> `Null); (match role with Some r -> `Text r | None -> `Null) ])
      in
      add 1 "ann@example.com" "ann" (Some "ann pw") (Some "Admin");
      add 2 "Bob@Example.com" "bob" (Some "bob pw") (Some "clerk");
      add 3 "cy@example.com" "cy" None (Some "admin");
      add 4 "dee@example.com" "dee" (Some "dee pw") None;
      Test.same (C.login_required (), C.login_available (), C.password_column ()) (true, true, Some "password_hash");
      Test.same (status (login (body "ANN@example.com" "ann pw"))) 200;
      let ann = cookie () in
      Test.same (kind ann) "table";
      Test.same (status (login {|{"username":"ann","password":"ann pw"}|})) 200;
      Test.same (status (login (body "Bob@Example.com" "bob pw"))) 403;
      Test.check "a clerk is told what role it takes" (Test.contains (error (login (body "bob" "bob pw"))) "isn't an administrator's");
      Test.same (status (login (body "cy@example.com" ""))) 422;
      Test.same (status (login (body "cy@example.com" "anything"))) 401;
      Test.same (status (login (body "dee@example.com" "dee pw"))) 403;
      Test.same (status (login (body "nobody@example.com" "x"))) 401;
      (* the session's account, as the app knows it *)
      (match session ann with Some s -> Test.same (Option.map (fun (u : Auth.user) -> (u.id, u.role)) (C.user_of s)) (Some ("1", "Admin")) | None -> raise (Test.Wrong "no session"));
      (* a new password, or another role, ends it; so does the row's end *)
      ignore (Sql.run "UPDATE users SET password_hash = ? WHERE id = 1" [ `Text (Auth.hash "new pw") ]);
      Test.same (kind ann) "none";
      Test.same (status (login (body "ann@example.com" "new pw"))) 200;
      let ann = cookie () in
      ignore (Sql.run "UPDATE users SET role = 'owner' WHERE id = 1" []);
      Test.same (kind ann) "none";
      Test.same (status (login (body "ann@example.com" "new pw"))) 200;
      let ann = cookie () in
      ignore (Sql.run "DELETE FROM users WHERE id = 1" []);
      Test.same (kind ann) "none";
      (* a table without a role column: nobody is an administrator by it *)
      Sql.batch "CREATE TABLE IF NOT EXISTS old_users AS SELECT id, email, password_hash FROM users; DROP TABLE users; ALTER TABLE old_users RENAME TO users;";
      Test.same (status (login (body "dee@example.com" "dee pw"))) 403;
      (* nor a table without a password column, nor one that holds the hash elsewhere *)
      Sql.batch "DROP TABLE users; CREATE TABLE users (id INTEGER PRIMARY KEY, email TEXT, hash TEXT);";
      ignore (Sql.run "INSERT INTO users VALUES (5, 'eve@example.com', ?)" [ `Text (Auth.hash "eve pw") ]);
      Test.same (C.password_column ()) (Some "hash");
      Test.same (status (login (body "eve@example.com" "eve pw"))) 403;
      Sql.batch "DROP TABLE users; CREATE TABLE users (id INTEGER PRIMARY KEY, email TEXT);";
      Test.same (C.login_required (), C.login_available ()) (true, false);
      Test.same (status (login (body "eve@example.com" "eve pw"))) 400;
      Sql.batch "DROP TABLE users; CREATE TABLE users (id INTEGER PRIMARY KEY, username TEXT, password TEXT, role TEXT);";
      ignore (Sql.run "INSERT INTO users VALUES (6, 'fay', ?, 'super')" [ `Text (Auth.hash "fay pw") ]);
      Test.same (status (login (body "fay" "fay pw"))) 200;
      Test.same (status (login {|{"username":"fay","password":"fay pw"}|})) 200;
      let fay = cookie () in
      Test.same (kind fay) "table";
      ignore (Sql.run "UPDATE users SET password = NULL" []);
      Test.same (kind fay) "none"))

let () = Test.case "an authenticator decides, and its accounts' role is followed" (fun () ->
  let accounts = Hashtbl.create 4 in
  Hashtbl.replace accounts "7" (Auth.user ~id:"7" ~name:"Gus" ~email:"gus@example.com" ~role:"admin" ());
  Lyn.Admin.authenticate (fun ~email ~password -> if password = "gus pw" then Hashtbl.find_opt accounts (if email = "gus@example.com" then "7" else "") else None);
  Auth.users (Hashtbl.find_opt accounts);
  Fun.protect ~finally:(fun () -> Lyn.Admin.authenticator := None; Auth.finder := None) (fun () ->
      Test.same (status (login (body "gus@example.com" "nope"))) 401;
      Test.same (status (login (body "gus@example.com" "gus pw"))) 200;
      let gus = cookie () in
      Test.same (kind gus) "app";
      Test.check "and the app's own session starts too" (List.exists (fun (k, v) -> k = "Set-Cookie" && String.starts_with ~prefix:"lyn_session=" v) (Lyn.Ctx.current ()).headers);
      (* any role the authenticator lets in, but another role later ends the session *)
      Hashtbl.replace accounts "7" (Auth.user ~id:"7" ~name:"Gus" ~email:"gus@example.com" ~role:"clerk" ());
      Test.same (kind gus) "none";
      Test.same (status (login (body "gus@example.com" "gus pw"))) 200;
      let gus = cookie () in
      Hashtbl.remove accounts "7";
      Test.same (kind gus) "none";
      (* a session for an account the app can't find, when the app has no finder at all: it stays *)
      Hashtbl.replace accounts "7" (Auth.user ~id:"7" ~name:"Gus" ~email:"gus@example.com" ~role:"admin" ());
      Test.same (status (login (body "gus@example.com" "gus pw"))) 200;
      let gus = cookie () in
      Auth.finder := None;
      Test.same (kind gus) "app";
      match session gus with Some s -> Test.same (Option.map (fun (u : Auth.user) -> (u.id, u.name, u.role)) (C.user_of s)) (Some ("7", "Gus", "admin")) | None -> raise (Test.Wrong "no session")))

let () = Test.case "cookies that aren't sessions, and sessions that are over" (fun () ->
  set "LYN_ADMIN_PASSWORD" "pw";
  Fun.protect ~finally:(fun () -> unset "LYN_ADMIN_PASSWORD") (fun () ->
      Test.same (List.map kind [ "lyn_admin=short"; "lyn_admin=" ^ String.make 201 'a'; "lyn_admin=" ^ String.make 40 'a'; "other=1" ]) [ "none"; "none"; "none"; "none" ];
      Test.same (status (login (body "admin" "pw"))) 200;
      let c = cookie () in
      Test.same (kind c) "env";
      (* idle for longer than 12 hours, or older than 7 days *)
      ignore (Sql.run "UPDATE lyn_admin_sessions SET seen = seen - 13 * 3600" []);
      Test.same (kind c) "none";
      Test.same (status (login (body "admin" "pw"))) 200;
      let c = cookie () in
      ignore (Sql.run "UPDATE lyn_admin_sessions SET created = created - 8 * 86400" []);
      Test.same (kind c) "none";
      (* a session row whose account isn't JSON any more *)
      Test.same (status (login (body "admin" "pw"))) 200;
      let c = cookie () in
      ignore (Sql.run "UPDATE lyn_admin_sessions SET user = 'not json'" []);
      (match session c with Some s -> Test.same s.who Json.Null | None -> raise (Test.Wrong "no session"));
      (* signing in again replaces the session the cookie named; signing out ends it *)
      Test.same (status (login ~cookie:c (body "admin" "pw"))) 200;
      Test.same (kind c) "none";
      let c = cookie () in
      let out = C.api_logout (H.Request.make ~headers:[ ("Cookie", c) ] "POST" "/_lyn/admin/api/logout") in
      Test.same (status out) 200;
      Test.same (kind c) "none";
      Test.same (status (C.api_logout (H.Request.make "GET" "/_lyn/admin/api/logout"))) 405;
      Test.same (status (C.api_logout (H.Request.make "POST" "/_lyn/admin/api/logout"))) 200))

let () = Test.case "ten attempts a minute from an address, twenty in five minutes for an account" (fun () ->
  set "LYN_ADMIN_PASSWORD" "pw";
  Fun.protect ~finally:(fun () -> unset "LYN_ADMIN_PASSWORD") (fun () ->
      let from_one = List.init 11 (fun i -> status (login ~peer:"10.7.0.1" (body ("someone" ^ string_of_int i) "wrong"))) in
      Test.same from_one (List.init 10 (fun _ -> 401) @ [ 429 ]);
      let r = login ~peer:"10.7.0.1" (body "admin" "pw") in
      Test.same (status r, H.Response.header r "Retry-After" <> None) (429, true);
      Test.check "it says how long" (Test.contains (error r) "Try again in");
      let one_account = List.init 21 (fun _ -> status (login (body "target" "wrong"))) in
      Test.same one_account (List.init 20 (fun _ -> 401) @ [ 429 ]);
      (* an address that signed in before isn't held back by others' attempts at the account *)
      Test.same (status (login ~peer:"10.7.0.2" (body "admin" "pw"))) 200;
      let others = List.init 21 (fun _ -> status (login (body "admin" "wrong"))) in
      Test.same (List.nth others 20) 429;
      Test.same (status (login ~peer:"10.7.0.2" (body "admin" "pw"))) 200;
      (* the attempts kept are cleaned up when there are very many *)
      for i = 0 to 10_001 do ignore (C.attempt ("many:" ^ string_of_int i) 10 (-1)) done;
      Test.same (C.attempt "many:0" 10 60) (Ok ());
      Test.check "only those still counting are kept" (Hashtbl.length C.buckets < 1000)))

let () = Test.case "sign-ins from one IPv6 network are counted together" (fun () ->
  set "LYN_ADMIN_PASSWORD" "pw";
  Fun.protect ~finally:(fun () -> unset "LYN_ADMIN_PASSWORD") (fun () ->
      (* (each for another account: that has a limit of its own) *)
      let try_ n peer = status (login ~peer (body (Printf.sprintf "somebody%d@example.com" n) "wrong")) in
      let first = List.init 10 (fun n -> try_ n (Printf.sprintf "2001:db8:9:1::%x" (n + 1))) in
      Test.same (List.sort_uniq compare first, try_ 10 "2001:db8:9:1:ffff::1", try_ 11 "2001:db8:9:2::1") ([ 401 ], 429, 401)))
