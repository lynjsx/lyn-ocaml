(* What Studio and the Admin Console make of names, values and text: one input at a time *)

module S = Lyn.Studio
module C = Lyn.Console
module G = Lyn.Guard

let () = Test.case "JSON a script can hold, whatever is in it" (fun () ->
  Test.same_text (C.script_json (Json.Str "a<b>&'\"\\\n</script><!--")) {|"a\u003Cb\u003E\u0026\u0027\u0022\\\n\u003C/script\u003E\u003C!--"|};
  Test.same_text (C.script_json (Json.Obj [ ("k\"ey", Json.Arr [ Json.Int 9007199254740993L; Json.Null; Json.Bool true ]); ("é", Json.Str "😀") ])) {|{"k\u0022ey":[9007199254740993,null,true],"é":"😀"}|};
  Test.same_text (C.script_json (Json.Str "")) {|""|})

let () = Test.case "the placeholders, filled in one pass" (fun () ->
  Test.same_text (C.fill "<b>__A__</b>__B___x_ __C" [ ("__A__", "__B__"); ("__B__", "b") ]) "<b>__B__</b>b_x_ __C";
  Test.same_text (C.fill "" [ ("__A__", "a") ]) "";
  Test.same_text (C.fill "__A_" [ ("__A__", "a") ]) "__A_")

let () = Test.case "the console's title" (fun () ->
  let before = Lyn.App.it.name in
  Fun.protect ~finally:(fun () -> Lyn.App.it.name <- before) (fun () ->
      Test.same (List.map (fun n -> Lyn.App.it.name <- n; C.title ()) [ "Shop"; "app"; ""; "<b>&" ]) [ "Shop Admin"; "Lyn Admin"; "Lyn Admin"; "<b>& Admin" ];
      Test.check "escaped in the page" (List.assoc "__ADMIN_TITLE__" (C.page_vars ()) = "&lt;b&gt;&amp; Admin")))

let () = Test.case "names made readable, and slugs" (fun () ->
  Test.same (List.map C.humanize [ "first_name"; "orderItems"; "a-b.c"; "URL"; "_x_"; ""; "ünï_code" ]) [ "First name"; "Order items"; "A b c"; "Url"; "X"; ""; "ünï code" ];
  Test.same (List.map C.slugify [ "Billing & Money"; "  "; "--a--"; "Ünï"; "ok" ]) [ "billing-money"; "general"; "a"; "n"; "ok" ])

let () = Test.case "the inputs of a panel's arguments" (fun () ->
  Test.same (List.map C.value_type [ "int"; " float "; "bool option"; "string"; "string list"; "int array"; "Json.t"; "int option list" ]) [ "int"; "float"; "bool"; "string"; "array"; "array"; "mixed"; "array" ];
  Test.same
    (List.map (fun (n, t) -> C.input_of n t)
       [ ("on", "bool"); ("n", "int"); ("x", "float"); ("tags", "array"); ("Password", "string"); ("api_token", "mixed"); ("work_email", "string"); ("date", "string"); ("due_date", "string");
         ("url", "string"); ("home_url", "string"); ("website", "string"); ("body", "string"); ("csv", "string"); ("name", "string") ])
    [ "checkbox"; "number"; "number"; "json"; "password"; "password"; "email"; "date"; "date"; "url"; "url"; "url"; "textarea"; "textarea"; "text" ])

let () = Test.case "guards as Studio writes them" (fun () ->
  Test.same (S.attributes [ G.Auth; G.Permission "a.b"; G.Role "admin"; G.Rate (5, 60); G.Public ]) [ "[@auth]"; {|[@permission "a.b"]|}; {|[@role "admin"]|}; "[@rate_limit 5, 60]"; "[@public]" ];
  Test.same (List.map S.protected [ [ G.Auth ]; [ G.Permission "p" ]; [ G.Role "r" ]; [ G.Rate (1, 1); G.Public ]; [] ]) [ true; true; true; false; false ])

let () = Test.case ".env values that are secrets, masked by character" (fun () ->
  Test.same (List.map S.secret_key [ "APP_KEY"; "db_password"; "STRIPE_SECRET"; "API_TOKEN"; "AUTH_URL"; "PRIVATE_X"; "AWS_CREDENTIALS"; "DATABASE_DSN"; "SLACK_WEBHOOK"; "PORT"; "NAME" ])
    [ true; true; true; true; true; true; true; true; true; false; false ];
  Test.same
    (List.map S.mask_middle [ ""; "1234567"; "abcdefgh"; "abcdefghijklmnop"; "ééééééééé"; "€€€€€€€€"; "😀😀😀😀😀😀😀😀"; "abcdefg\xF0" ])
    [ "••••••••"; "••••••••"; "ab••••••••gh"; "abcd••••••••mnop"; "éé••••••••éé"; "€€••••••••€€"; "😀😀••••••••😀😀"; "ab••••••••g\xF0" ])

let () = Test.case "the arguments of Studio's calls" (fun () ->
  let j = Json.Obj [ ("s", Str " x "); ("i", Int 7L); ("f", Float 2.9); ("t", Bool true); ("one", Str "1"); ("yes", Str "true"); ("n", Str " 12 "); ("bad", Str "x"); ("zero", Int 0L); ("null", Null) ] in
  Test.same (List.map (S.arg_string j) [ "s"; "i"; "f"; "missing"; "null" ]) [ "x"; "7"; ""; ""; "" ];
  Test.same (List.map (S.arg_bool j) [ "t"; "i"; "zero"; "one"; "yes"; "s"; "missing" ]) [ true; true; false; true; true; false; false ];
  Test.same (List.map (S.arg_int j) [ "i"; "f"; "n"; "bad"; "t"; "missing" ]) [ Some 7; Some 2; Some 12; None; None; None ];
  Test.same (List.map (C.scalar j) [ "s"; "i"; "f"; "t"; "missing" ]) [ "x"; "7"; "2.9"; ""; "" ];
  Test.same (List.map C.arg_text [ Json.Str "a"; Int 3L; Float 0.1; Bool true; Bool false; Null; Arr [] ]) [ Some "a"; Some "3"; Some "0.10000000000000001"; Some "true"; Some "false"; None; Some "[]" ];
  Test.same (List.map (fun j -> C.id_of j) [ Json.Obj [ ("id", Int 3L) ]; Obj [ ("id", Int 0L) ]; Obj [ ("id", Str "4") ]; Obj [ ("id", Str "x") ]; Obj [ ("id", Str "-1") ]; Obj [] ]) [ Some 3; None; Some 4; None; None; None ];
  let l = Json.Obj [ ("a", Arr [ Str "x"; Int 2L; Null; Float 1.5 ]) ] in
  Test.same (C.strs l "a", C.ints l "a", C.ints (Json.Obj [ ("a", Arr [ Str "3"; Str "x" ]) ]) "a") ([ "x"; "2" ], [ 2 ], [ 3 ]);
  Test.same (List.map S.value [ Lyn.Sqlite.Null; Int 1L; Float 0.5; Text "t"; Blob "\000\001\002" ]) [ Json.Null; Int 1L; Float 0.5; Str "t"; Str "<3 bytes>" ];
  Test.same_text (S.quote_ident {|a"b|}) {|"a""b"|};
  Test.same (S.body_json (Lyn.Http.Request.make ~body:"[1]" "POST" "/")) (Json.Obj []);
  Test.same (S.query (Lyn.Http.Request.make "GET" "/?q=%20a%20&e=") "q", S.query (Lyn.Http.Request.make "GET" "/") "q") ("a", ""))

let () = Test.case "what lyno serve wrote, when it isn't there or isn't right" (fun () ->
  let dir = Filename.concat (Filename.get_temp_dir_name ()) ("lyn-inside-" ^ string_of_int (Unix.getpid ())) in
  (try Unix.mkdir dir 0o755 with Unix.Unix_error (EEXIST, _, _) -> ());
  let put name text = let p = Filename.concat dir name in Out_channel.with_open_bin p (fun oc -> output_string oc text); p in
  let env k v = Unix.putenv k v in
  Fun.protect ~finally:(fun () -> env "LYN_STUDIO_DATA" ""; env "LYN_GRAPH" "") (fun () ->
      env "LYN_STUDIO_DATA" "";
      Test.same (S.data ()) (Json.Obj []);
      env "LYN_STUDIO_DATA" (Filename.concat dir "missing.json");
      Test.same (S.data ()) (Json.Obj []);
      env "LYN_STUDIO_DATA" (put "junk.json" "{nope");
      Test.same (S.data ()) (Json.Obj []);
      env "LYN_STUDIO_DATA" (put "data.json" {|{"components":[{"name":"A"}]}|});
      Test.same (List.length (S.list (S.data ()) "components")) 1;
      let graph () = let a = S.graph () in (a.status, a.body) in
      env "LYN_GRAPH" "";
      Test.same (fst (graph ())) 500;
      env "LYN_GRAPH" (Filename.concat dir "missing-graph.json");
      Test.check "not made yet" (let s, b = graph () in s = 500 && Test.contains b "hasn't made");
      env "LYN_GRAPH" (put "bad-graph.json" {|{"error":"it doesn't compile"}|});
      Test.same (graph ()) (500, {|{"error":"it doesn't compile"}|});
      env "LYN_GRAPH" (put "graph.json" {|{"nodes":[]}|});
      Test.same (graph ()) (200, {|{"nodes":[]}|})))

let () = Test.case "Studio's page has the graph in its one placeholder, and a policy of its own" (fun () ->
  let p = S.page_html () in
  Test.check "no placeholder left" (not (Test.contains p "__STUDIO_GRAPH_JS__"));
  Test.check "the graph is in it" (Test.contains p Lyn.Shared_ui.studio_graph);
  let a = S.page () in
  Test.same (Lyn.Http.Response.header a "Content-Security-Policy") (Some S.csp);
  Test.check "its scripts are inline only, and it can't be framed" (Test.contains S.csp "script-src 'unsafe-inline'" && Test.contains S.csp "frame-ancestors 'none'" && not (Test.contains S.csp "unsafe-eval")))
