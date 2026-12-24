(* Studio's profiler, from inside: what it keeps of a request, and the secrets it never keeps *)

module P = Lyn.Profiler
module H = Lyn.Http

let () = Test.case "names that hold secrets" (fun () ->
  Test.same
    (List.map P.sensitive [ "password"; "PASSWORD"; "new_password"; "Api_Key"; "stripe_secret"; "csrf_token"; "cvv"; "ssn"; "passwordless"; "apiKey"; "X-Auth-Token"; "card-number"; "user.ssn"; "session"; "className"; "keyboard"; "monkey"; "name"; "" ])
    [ true; true; true; true; true; true; true; true; true; true; true; true; true; false; false; false; false; false; false ])

let () = Test.case "what is kept of JSON: secrets masked, deep and long things cut" (fun () ->
  let deep = List.fold_left (fun j _ -> Json.Arr [ j ]) (Json.Str "bottom") (List.init 12 Fun.id) in
  let long = String.make 1500 'x' in
  let cleaned = P.clean (Json.Obj [ ("password", Str "hunter2"); ("nested", Obj [ ("api_key", Int 5L); ("ok", Str "fine") ]); ("deep", deep); ("long", Str long); ("many", Arr (List.init 150 (fun i -> Json.Int (Int64.of_int i)))); ("n", Null) ]) in
  Test.same (Json.get cleaned "password") (Some (Json.Str P.mask));
  Test.same (Option.bind (Json.get cleaned "nested") (fun n -> Json.get n "api_key")) (Some (Json.Str P.mask));
  Test.same (Option.bind (Json.get cleaned "nested") (fun n -> Json.get n "ok")) (Some (Json.Str "fine"));
  Test.same (String.length (Json.get_string cleaned "long")) (1000 + String.length "…");
  Test.same (List.length (Json.get_array cleaned "many")) 100;
  Test.same (Json.get (P.clean (Json.Obj (List.init 103 (fun i -> (string_of_int i, Json.Null))))) "…") (Some (Json.Str "(3 more)"));
  Test.check "nothing deeper than eight" (Test.contains (Json.to_string cleaned) {|"…"|} && not (Test.contains (Json.to_string cleaned) "bottom"));
  Test.same (P.headers [ ("Cookie", "a=b"); ("Authorization", "Bearer x"); ("X-Api-Key", "k"); ("Accept", String.make 600 'a') ])
    (Json.Obj [ ("Cookie", Str P.mask); ("Authorization", Str P.mask); ("X-Api-Key", Str P.mask); ("Accept", Str (String.make 500 'a' ^ "…")) ]);
  Test.same (List.map P.value [ Lyn.Sqlite.Null; Int 1L; Float 1.5; Text (String.make 201 'b'); Blob "abc" ]) [ Json.Null; Int 1L; Float 1.5; Str (String.make 200 'b' ^ "…"); Str "<3 bytes>" ])

let () = Test.case "a server function's values, by the names of its parameters" (fun () ->
  let names = function "Accounts.sign_in" -> [ "email"; "password" ] | _ -> [] in
  let call fn args = Json.Obj [ ("fn", Str fn); ("args", Arr args) ] in
  Test.same (P.rpc_args names (call "Accounts.sign_in" [ Str "a@b.c"; Str "pw"; Str "extra" ])) (call "Accounts.sign_in" [ Str "a@b.c"; Str P.mask; Str P.mask ]);
  Test.same (P.rpc_args names (call "Other.f" [ Int 1L; Float 2.; Bool true; Null; Str "text"; Arr [] ])) (call "Other.f" [ Int 1L; Float 2.; Bool true; Null; Str P.mask; Str P.mask ]);
  Test.same (P.rpc_args names (Json.Obj [ ("batch", Arr [ call "Accounts.sign_in" [ Str "x"; Str "y" ]; Str "junk" ]) ]))
    (Json.Obj [ ("batch", Arr [ call "Accounts.sign_in" [ Str "x"; Str P.mask ]; Str "junk" ]) ]);
  Test.same (P.rpc_args names (Json.Obj [ ("fn", Int 1L); ("token", Str "t") ])) (Json.Obj [ ("fn", Int 1L); ("token", Str P.mask) ]);
  (* a value that is secret in one place is in the others too *)
  let secrets = Hashtbl.create 4 in
  Test.same (P.rpc_args ~secrets names (call "Accounts.sign_in" [ Str "it is hunter2!"; Str "hunter2" ])) (call "Accounts.sign_in" [ Str ("it is " ^ P.mask ^ "!"); Str P.mask ]);
  let kept = Hashtbl.create 4 in
  P.collect kept (Json.Obj [ ("password", Str "a"); ("list", Arr [ Obj [ ("token", Str "b") ]; Str "c" ]); ("secret", Str ""); ("x_token", Arr [ Str "d"; Obj [ ("n", Int 12345L); ("k", Int 12L); ("f", Float 1.25); ("b", Bool true) ] ]) ]);
  Test.same (List.sort compare (List.of_seq (Hashtbl.to_seq_keys kept))) [ "1.25"; "12345"; "a"; "b"; "d" ])

(* with a file of its own, and as it was afterwards *)
let recording f =
  let dir = Filename.concat (Filename.get_temp_dir_name ()) (Printf.sprintf "lyn-inside-profiler-%d" (Unix.getpid ())) and file = !P.file in
  P.file := Filename.concat dir "profiler.json";
  Fun.protect ~finally:(fun () -> P.on := false; Lyn.Sql.trace := None; P.file := file; Lyn.Remote.remove dir) f

let () = Test.case "a statement's values: hidden by their column's name, as one of the request's secrets, or as a password's hash" (fun () ->
  let secrets = Hashtbl.create 4 in
  List.iter (fun s -> Hashtbl.replace secrets s ()) [ "hunter2"; "12345678" ];
  let values sql bindings = match Json.get (P.query_json secrets { sql; bindings; rows = 0; ms = 0.; at = 0. }) "bindings" with Some (Json.Arr l) -> l | _ -> [] in
  let m = Json.Str P.mask in
  Test.same (values "UPDATE users SET name = ?, password = ?, api_token = ? WHERE id = ?" [ Text "Ann"; Text "tea"; Int 1234L; Int 7L ]) [ Str "Ann"; m; m; Int 7L ];
  Test.same (values "INSERT INTO users (email, secret, ssn, note) VALUES (?, ?, ?, ?)" [ Text "ann@x.example"; Null; Blob "123"; Float 1.5 ]) [ Str "ann@x.example"; Null; m; Float 1.5 ];
  Test.same (values "SELECT * FROM users WHERE token = ? OR name = ?" [ Text "abc"; Text "abc" ]) [ m; Str "abc" ];
  (* by what it is, wherever it goes *)
  Test.same (values "UPDATE users SET name = ?, age = ?, size = ?, note = ?" [ Text "hunter2"; Int 12345678L; Int 1234567L; Text "$2y$10$abcdefghijklmnopqrstuv" ]) [ m; m; Int 1234567L; m ];
  Test.same (values "UPDATE users SET name = ?" [ Text "it says hunter2 here" ]) [ Str ("it says " ^ P.mask ^ " here") ])

let () = Test.case "a request, as the profiler keeps it" (fun () -> recording @@ fun () ->
  P.on := true;
  P.entries := [];
  let keep ?(path = "/x") ?(meth = "POST") ?(kind = "application/json") ?(answer = H.Response.json (Json.Obj [ ("token", Str "t"); ("ok", Bool true) ])) ?(queries = []) ?(error = None) body =
    let r = H.Request.make ~headers:[ ("Content-Type", kind); ("Cookie", "s=1") ] ~body meth path in
    P.record r answer ~route:(Json.Str "route") ~ms:1.234 ~queries ~error ~user:Json.Null;
    List.hd !P.entries
  in
  let q sql bindings : P.query = { sql; bindings; rows = 1; ms = 0.5; at = 0. } in
  let e = keep ~path:"/login?token=abc&page=2" ~queries:[ q "SELECT ? , ?" [ Text "hunter2"; Text "ann" ] ] {|{"email":"ann","password":"hunter2"}|} in
  Test.same_text (Json.get_string e "uri") ("/login?token=" ^ P.mask ^ "&page=2");
  Test.check "the password is masked in the body, the query and the SQL values" (not (Test.contains (Json.to_string e) "hunter2") && not (Test.contains (Json.to_string e) "abc"));
  Test.check "the cookie too" (not (Test.contains (Json.to_string e) "s=1"));
  Test.check "the answer's token" (Test.contains (Json.to_string (Option.get (Json.get e "response"))) P.mask);
  (* a secret of an address in an address: in the query, a field, JSON, a header, an answer, an error *)
  let once = "%2Freset%3Ftoken%3DS3cr" and twice = "%252Freset%253Ftoken%253DS3cr" in
  List.iter (fun next ->
      let e = keep ~path:("/login?next=" ^ next ^ "&page=2") ~kind:"application/x-www-form-urlencoded" ("page=2&next=" ^ next) ~queries:[ q "SELECT ?" [ Text ("/reset?token=S3cr") ] ] ~error:(Some ("no page at /login?next=" ^ next))
          ~answer:(H.Response.with_header "Location" ("/login?next=" ^ next) (H.Response.html ("<a href=\"/login?next=" ^ next ^ "\">in</a> S3cr"))) in
      let all = Json.to_string e in
      Test.check (next ^ ": " ^ all) (not (Test.contains all "S3cr") && not (Test.contains all "PW9") && Test.contains (Json.get_string e "uri") "page=2"))
    [ "/reset?token=S3cr"; once; twice; "http://a:PW9@h/?token=S3cr" ];
  let e = keep (Printf.sprintf {|{"next":"/login?next=%s","deep":{"at":"see https://h/x?api_key=S3cr&page=2 for more"}}|} twice) in
  Test.check "JSON" (not (Test.contains (Json.to_string e) "S3cr") && Test.contains (Json.to_string e) "&page=2 for more");
  let form = keep ~kind:"application/x-www-form-urlencoded" "name=ann&password=hunter2" in
  Test.check "a form" (not (Test.contains (Json.to_string form) "hunter2") && Test.contains (Json.to_string form) "ann");
  let text = keep ~kind:"text/plain" ~answer:(H.Response.text (String.make 5000 't')) "plain body" in
  Test.check "a body that is neither JSON nor a form is its size; a long text answer is cut" (Test.contains (Json.to_string text) "<10 bytes>" && Test.contains (Json.to_string text) "…");
  let junk = keep ~answer:(H.Response.make ~kind:"application/json" "{not json") "{not json" in
  Test.check "JSON that isn't" (Test.contains (Json.to_string junk) "{not json");
  let binary = keep ~kind:"application/octet-stream" ~answer:(H.Response.make ~kind:"image/png" "\137PNG") "\000\001" in
  Test.same (Option.bind (Json.get binary "response") (fun r -> Json.get r "preview")) (Some Json.Null);
  let rpc = keep ~path:"/_lyn/rpc" {|{"fn":"Nobody.f","args":["s3cret"]}|} in
  Test.check "an RPC's values" (not (Test.contains (Json.to_string rpc) "s3cret"));
  let failed = keep ~error:(Some "Boom") ~answer:(H.Response.text ~status:500 "x") "" in
  Test.same (Json.get_string failed "error", Json.get_int failed "status") ("Boom", 500);
  (* at most 80, the newest first; kept in the file, and read back *)
  for _ = 1 to 90 do ignore (keep "") done;
  Test.same (List.length (P.all ())) 80;
  P.entries := [];
  P.load ();
  Test.same (List.length (P.all ())) 80;
  P.clear ();
  P.load ();
  Test.same (P.all ()) [];
  (* a file that isn't JSON, or isn't there, is no entries *)
  Out_channel.with_open_bin !P.file (fun oc -> output_string oc "nope");
  P.load ();
  Test.same (P.all ()) [];
  P.file := "/nonexistent-dir-for-lyn/x/profiler.json";
  P.load ();
  P.save ();
  Test.same (P.all ()) [])

let () = Test.case "which requests are kept, and an answer that fails" (fun () -> recording @@ fun () ->
  P.on := true;
  P.entries := [];
  let r p = H.Request.make "GET" p in
  Test.same
    (List.map (fun p -> P.wanted (r p)) [ "/"; "/_lyn/studio"; "/_lyn/studio/api/overview"; "/_lyn/studioX"; "/_lyn/hmr"; "/_lyn/live/x"; "/_lyn/health"; "/_lyn/admin/api/schema"; "/_lyn/admin/api/invoke"; "/_lyn/lyn.js"; "/app.js" ])
    [ true; false; false; true; false; false; false; false; true; false; true ];
  P.on := false;
  Test.same (P.wanted (r "/")) false;
  P.on := true;
  Lyn.Sql.trace := Some P.trace;
  let around p f = P.around (r p) ~user:(fun () -> Json.Null) ~route:(fun () -> Json.Null) f in
  Test.same (around "/_lyn/studio" (fun () -> H.Response.text "s")).status 200;
  Test.same (P.all ()) [];
  Test.same (around "/ok" (fun () -> Sql.count "SELECT ?" [ `Int 1 ] |> ignore; H.Response.text "ok")).status 200;
  Test.same (Json.get_int (List.hd (P.all ())) "queryCount") 1;
  Test.same (around "/502" (fun () -> H.Response.text ~status:502 "bad")).status 502;
  Test.same_text (Json.get_string (List.hd (P.all ())) "error") "HTTP 502";
  (match around "/raise" (fun () -> failwith "boom") with _ -> raise (Test.Wrong "it should raise") | exception Failure m -> Test.same_text m "boom");
  Test.check "kept as an error" (Test.contains (Json.get_string (List.hd (P.all ())) "error") "boom");
  P.on := false;
  Lyn.Sql.trace := None)
