(* Who counts as the developer at this computer (Local_visitor), for Studio, the Admin Console without a password and
   its quick sign-in. A tunnel (ngrok, cloudflared) or a proxy connects from 127.0.0.1 for visitors anywhere: they get
   none of them. The same cases as lyn-php's tests/LocalVisitorTest.php. *)

module V = Lyn.Local_visitor
module C = Lyn.Console
module S = Lyn.Studio
module H = Lyn.Http

(* what visitors of a tunnel send: its own name, or the Host rewritten to localhost, with each kind of header *)
let tunnels =
  [ ("its own name", [ ("Host", "abc.example-tunnel.dev"); ("X-Forwarded-For", "203.0.113.9"); ("Origin", "https://abc.example-tunnel.dev") ]);
    ("Host rewritten", [ ("Host", "localhost:8080"); ("X-Forwarded-For", "203.0.113.9") ]);
    ("a visitor who says 127.0.0.1", [ ("Host", "localhost"); ("X-Forwarded-For", "127.0.0.1, 203.0.113.9") ]);
    ("IPv6", [ ("Host", "localhost"); ("X-Forwarded-For", "2001:db8::7") ]);
    ("X-Real-IP", [ ("Host", "localhost"); ("X-Real-IP", "203.0.113.9") ]);
    ("CF-Connecting-IP", [ ("Host", "127.0.0.1:8080"); ("CF-Connecting-IP", "203.0.113.9") ]);
    ("True-Client-IP", [ ("Host", "localhost"); ("True-Client-IP", "203.0.113.9") ]);
    ("X-Client-IP", [ ("Host", "localhost"); ("X-Client-IP", "203.0.113.9") ]);
    ("X-Cluster-Client-IP", [ ("Host", "localhost"); ("X-Cluster-Client-IP", "203.0.113.9") ]);
    ("Fly-Client-IP", [ ("Host", "localhost"); ("Fly-Client-IP", "203.0.113.9") ]);
    ("a tunnel in front of a local proxy", [ ("Host", "localhost"); ("X-Forwarded-For", "203.0.113.9:4000, 127.0.0.1") ]);
    ("Forwarded after a quote the visitor left open", [ ("Host", "localhost"); ("Forwarded", {|for="127.0.0.1:, for="203.0.113.9:4711";host="localhost:8080"|}) ]);
    ("the same with a bracket", [ ("Host", "localhost"); ("Forwarded", {|for="[::1], for="[2001:db8::7]:4711"|}) ]);
    ("the same without quotes of its own", [ ("Host", "localhost"); ("Forwarded", {|for="127.0.0.1:, for=203.0.113.9|}) ]);
    ("more than an address", [ ("Host", "localhost"); ("X-Forwarded-For", "127.0.0.1:80 203.0.113.9") ]);
    ("Forwarded", [ ("Host", "localhost"); ("Forwarded", {|for=127.0.0.1, for="[2001:db8::7]:4711";proto=https|}) ]);
    ("an address it hides", [ ("Host", "localhost"); ("X-Forwarded-For", "unknown") ]);
    ("only the name", [ ("Host", "localhost"); ("X-Forwarded-Host", "abc.example-tunnel.dev") ]);
    ("the second of two lines", [ ("Host", "localhost"); ("X-Forwarded-For", "127.0.0.1"); ("X-Forwarded-For", "203.0.113.9") ]);
    ("under another spelling", [ ("Host", "localhost"); ("X_Forwarded_For", "203.0.113.9") ]);
    ("an address with a port but no number", [ ("Host", "localhost"); ("X-Forwarded-For", "127.0.0.1:") ]);
    ("an empty bracket", [ ("Host", "localhost"); ("X-Forwarded-For", "[]:80") ]);
    ("brackets in the name", [ ("Host", "localhost"); ("X-Forwarded-For", "[::1]]") ]);
    ("a short address", [ ("Host", "localhost"); ("X-Real-IP", "127.1") ]);
    ("an address as a number", [ ("Host", "localhost"); ("X-Real-IP", "2130706433") ]);
    ("a zone", [ ("Host", "localhost"); ("X-Real-IP", "::1%lo0") ]);
    ("bytes that aren't text", [ ("Host", "localhost"); ("X-Forwarded-For", "127.0.0.1\xff") ]) ]

let local =
  [ ("localhost", [ ("Host", "localhost:8080"); ("Origin", "http://localhost:8080"); ("Sec-Fetch-Site", "same-origin") ]);
    ("127.0.0.1", [ ("Host", "127.0.0.1:8080") ]);
    ("[::1]", [ ("Host", "[::1]:8080") ]);
    ("app.localhost", [ ("Host", "app.localhost") ]);
    ("no Host", []);
    ("behind a local proxy", [ ("Host", "localhost:8080"); ("X-Forwarded-For", "127.0.0.1"); ("X-Forwarded-Host", "localhost:8080"); ("X-Forwarded-Proto", "http") ]);
    ("a local proxy", [ ("Host", "localhost"); ("Forwarded", {|for="[::1]:4711";proto=http|}); ("X-Real-IP", "::1") ]);
    ("an empty header", [ ("Host", "localhost"); ("X-Forwarded-For", "") ]);
    ("loopback addresses only, with ports", [ ("Host", "localhost"); ("X-Forwarded-For", "127.0.0.1:5000, [::1]:80, ::ffff:127.0.0.9, 127.255.0.1") ]);
    ("Forwarded without for=", [ ("Host", "localhost"); ("Forwarded", "proto=https;by=203.0.113.1") ]);
    ("Via, which names no address", [ ("Host", "localhost"); ("Via", "1.1 proxy") ]) ]

let req ?(peer = "127.0.0.1") headers = H.Request.make ~peer ~headers "GET" "/"

let () = Test.case "addresses and names of this computer" (fun () ->
  List.iter (fun a -> Test.check (a ^ " is this computer") (V.is_loopback a))
    [ "127.0.0.1"; "127.8.9.10"; "127.255.255.255"; "::1"; "0:0:0:0:0:0:0:1"; "::ffff:127.0.0.1"; "::FFFF:127.1.2.3"; "0:0:0:0:0:ffff:7f00:1"; " 127.0.0.1 "; "localhost"; "LocalHost" ];
  List.iter (fun a -> Test.check ("'" ^ a ^ "' isn't") (not (V.is_loopback a)))
    [ ""; "128.0.0.1"; "10.0.0.1"; "0.0.0.0"; "::"; "::2"; "::ffff:10.0.0.1"; "2001:db8::1"; "127.0.0.1.evil.test"; "127.1"; "2130706433"; "unknown"; "127.0.0.01";
      "0127.0.0.1"; "127.0.0.256"; "127.0.0"; "127.0.0.1.1"; "127..0.1"; "[::1]"; "::1%lo0"; "::127.0.0.1"; "1:2:3:4:5:6:7:8:9"; "1::2::3"; ":::1"; "::1:"; "12345::1";
      "g::1"; "::ffff:127.0.0.1.1"; "127.0.0.1::"; "1:2:3:4:5:6:7:8"; "1:2:3:4:5:6:7::8"; "-127.0.0.1"; "127.0.0.+1"; "１２７.0.0.1"; "127.0.0.1\x00" ];
  (* :: stands for at least one group; eight groups with it are nine *)
  Test.same (List.map V.is_loopback [ "0:0:0:0:0:0:0::1"; "0:0:0:0:0:0::1"; "::0:0:0:0:0:0:1" ]) [ false; true; true ];
  List.iter (fun h -> Test.check (h ^ " names this computer") (V.is_local_host h)) [ "localhost"; "LOCALHOST:8080"; "a.localhost"; "127.0.0.1:80"; "[::1]"; "[::1]:80"; "::1" ];
  List.iter (fun h -> Test.check (h ^ " doesn't") (not (V.is_local_host h)))
    [ ""; ":80"; "[]"; "[::1"; "evil.test"; "localhost.evil.test"; "evillocalhost"; "localhost@evil.test"; "192.168.1.5"; "0.0.0.0"; "[2001:db8::1]" ];
  Test.same (List.map V.host_name [ " LocalHost:8080 "; "[::1]:3000"; "[]"; "[::1"; "::1"; ":80"; "a.b:1"; "" ]) [ Some "localhost"; Some "::1"; None; None; Some "::1"; None; Some "a.b"; None ];
  Test.same (List.map V.header_name [ "X_Forwarded_For"; "X.Forwarded.For"; "x-forwarded_for"; "X Forwarded~For"; "Ä" ]) [ "x-forwarded-for"; "x-forwarded-for"; "x-forwarded-for"; "x-forwarded-for"; "--" ];
  (* headers never make someone who connects from elsewhere local *)
  Test.same (V.is_local (req ~peer:"192.168.1.20" [ ("X-Forwarded-For", "127.0.0.1"); ("Host", "localhost") ])) false;
  Test.same (List.map (fun peer -> V.is_local (req ~peer [])) [ ""; "local"; "10.0.0.1"; "::1"; "127.0.0.2" ]) [ false; false; false; true; true ])

let () = Test.case "headers under every name, and every line of them" (fun () ->
  List.iter
    (fun (case, headers) ->
      Test.check ("a tunnel's visitor: " ^ case) (V.remote_header headers <> None);
      Test.check case (not (V.is_local (req headers))))
    tunnels;
  List.iter
    (fun (case, headers) ->
      Test.same (V.remote_header headers) None;
      Test.check ("at this computer: " ^ case) (V.is_local (req ~peer:"::1" headers)))
    local;
  (* the visitor's own line can't hide the tunnel's, whichever comes first and however it is spelled *)
  List.iter
    (fun name ->
      Test.same (V.remote_header [ ("X-Forwarded-For", "203.0.113.9"); (name, "127.0.0.1") ]) (Some "X-Forwarded-For: 203.0.113.9");
      Test.same (V.remote_header [ (name, "127.0.0.1"); ("X-Forwarded-For", "203.0.113.9") ]) (Some "X-Forwarded-For: 203.0.113.9"))
    [ "X_Forwarded_For"; "X.Forwarded.For"; "x-forwarded_for" ];
  Test.same (V.remote_header [ ("X_REAL_IP", "203.0.113.9") ]) (Some "X-Real-Ip: 203.0.113.9");
  Test.same (V.remote_header [ ("X.Forwarded.For", "203.0.113.9") ]) (Some "X-Forwarded-For: 203.0.113.9");
  Test.check "glued to a folded line" (V.remote_header [ (" cX-Forwarded-For", "127.0.0.1") ] <> None);
  Test.check "glued to a line without a colon" (V.remote_header [ ("X-AX-Forwarded-For", "203.0.113.9") ] <> None);
  Test.same (V.remote_header [ ("X-AX-Forwarded-For", "127.0.0.1"); ("X-Forwarded-Hosts", "evil.test"); ("Forwarded-For", "203.0.113.9") ]) None;
  (* in a fixed order: the address headers first, then Forwarded, then X-Forwarded-Host *)
  Test.same (V.remote_header [ ("X-Forwarded-Host", "evil.test"); ("Forwarded", "for=203.0.113.1"); ("Fly-Client-IP", "203.0.113.2"); ("X-Real-IP", "203.0.113.3") ]) (Some "X-Real-Ip: 203.0.113.3");
  Test.same (V.remote_header [ ("X-Forwarded-Host", "evil.test"); ("Forwarded", "for=203.0.113.1") ]) (Some "Forwarded: for=203.0.113.1");
  (* the name the app is known by, passed on by a local proxy; or a local name *)
  Test.same (V.remote_header [ ("Host", "myapp.test"); ("X-Forwarded-Host", "myapp.test:443") ]) None;
  Test.same (V.remote_header [ ("Host", "myapp.test"); ("X-Forwarded-Host", "app.localhost, [::1]:8080") ]) None;
  Test.same (V.remote_header [ ("Host", "myapp.test"); ("X-Forwarded-Host", "other.test") ]) (Some "X-Forwarded-Host: other.test");
  Test.same (V.remote_header [ ("X-Forwarded-Host", "[]") ]) None;
  Test.check "a name that isn't one, with a Host" (V.remote_header [ ("Host", "myapp.test"); ("X-Forwarded-Host", "[") ] <> None);
  (* Forwarded's for=, in any case and with spaces, and only for= *)
  Test.same (V.forwarded_for {|For = "a" ; FOR=b,for=;by=c, x;for="d,e"|}) [ {|"a"|}; "b"; ""; {|"d,e"|} ];
  Test.same (V.forwarded_for {|proto=http;for="open|}) [ {|"open|} ];
  Test.same (V.forwarded_for "before=1;xfor=203.0.113.9") [];
  Test.same (List.map V.hop_address [ "1.2.3.4:80"; "[::1]:80"; "[::1]"; "::1"; "a:b:c"; "[::1]x"; "[x]]:80"; "1.2.3.4:8a"; ":80" ]) [ "1.2.3.4"; "::1"; "::1"; "::1"; "a:b:c"; "[::1]x"; "[x]]:80"; "1.2.3.4:8a"; ":80" ];
  (* what a refusal says *)
  Test.same (V.reason (req [])) "";
  Test.check "as lyn-hmr says it" (Test.contains (V.reason (req [ ("X-Forwarded-For", "unknown") ])) "gave another host name or hid the address");
  Test.check "which header" (Test.contains (V.reason (req [ ("X-Forwarded-For", "203.0.113.9") ])) "(X-Forwarded-For: 203.0.113.9)");
  Test.check "never long" (String.length (V.reason (req [ ("X-Forwarded-For", String.make 5000 '9') ])) < 300);
  Test.check "only printable" (Test.contains (V.reason (req [ ("X-Forwarded-For", "\xff\x01 x") ])) "(X-Forwarded-For: ?? x)"))

let with_env k v f = let old = Sys.getenv_opt k in Unix.putenv k v; Fun.protect ~finally:(fun () -> Unix.putenv k (Option.value ~default:"" old)) f
let set k v = Hashtbl.replace Lyn.Config.file k v
let unset k = Hashtbl.remove Lyn.Config.file k

let studio ?(peer = "127.0.0.1") headers = S.handle (H.Request.make ~peer ~headers:(("X-Lyn-Studio", "1") :: headers) "GET" "/_lyn/studio/api/routes")

let () = Test.case "Studio stays here" (fun () ->
  List.iter (fun (case, headers) -> Test.same ((studio headers).status, case) (200, case)) local;
  (* the tunnel's name allowed, as the refusal of an unknown Host suggests, still isn't the developer *)
  set "LYN_STUDIO_HOSTS" "abc.example-tunnel.dev,myapp.test";
  Fun.protect ~finally:(fun () -> unset "LYN_STUDIO_HOSTS") (fun () ->
      List.iter (fun (case, headers) -> Test.same ((studio headers).status, case) (403, case)) tunnels;
      Test.check "says why" (Test.contains (studio (List.assoc "X-Real-IP" tunnels)).body "X-Real-Ip: 203.0.113.9");
      Test.same (studio [ ("Host", "myapp.test"); ("X-Forwarded-For", "127.0.0.1"); ("X-Forwarded-Host", "myapp.test") ]).status 200;
      Test.same (studio ~peer:"192.168.1.20" [ ("Host", "localhost") ]).status 403;
      (* TRUSTED_PROXIES makes no one local: the address that connected counts, not the one a proxy names *)
      set "TRUSTED_PROXIES" "192.168.1.0/24,192.168.1.20";
      Fun.protect ~finally:(fun () -> unset "TRUSTED_PROXIES") (fun () ->
          Test.same (studio ~peer:"192.168.1.20" [ ("Host", "localhost"); ("X-Forwarded-For", "127.0.0.1") ]).status 403));
  (* a guard decides on its own *)
  S.guard := Some (fun _ -> true);
  Fun.protect ~finally:(fun () -> S.guard := None) (fun () -> Test.same (studio (List.assoc "its own name" tunnels)).status 200))

let () = Test.case "Studio answers only what a browser sends about its own pages" (fun () ->
  let here = [ ("Host", "localhost") ] in
  List.iter
    (fun (value, want) -> Test.same ((studio (("Sec-Fetch-Site", value) :: here)).status, value) (want, value))
    [ ("same-origin", 200); ("Same-Site", 200); ("none", 200); (" none ", 200); ("", 200); ("cross-site", 403); ("bogus", 403); ("same-origin, cross-site", 403) ];
  (* two lines of one: no browser sends them *)
  Test.same (studio (("Sec-Fetch-Site", "same-origin") :: ("Sec-Fetch-Site", "same-origin") :: here)).status 403;
  Test.same (studio (("Origin", "http://localhost") :: here)).status 200;
  Test.same (studio (("Origin", "http://localhost") :: ("Origin", "http://localhost") :: here)).status 403;
  Test.same (studio (("Origin", "null") :: here)).status 200;
  (* bytes that aren't text, where the rules read them: refused, never a 500 *)
  List.iter
    (fun h -> Test.same ((studio h).status, fst (List.hd h)) (403, fst (List.hd h)))
    [ [ ("Host", "local\xffhost") ]; [ ("Origin", "http://\xff.test"); ("Host", "localhost") ]; [ ("Sec-Fetch-Site", "same-\xc3"); ("Host", "localhost") ]; [ ("Host", "localhost\000.evil") ] ];
  Test.check "says what" (Test.contains (studio [ ("Host", "local\xffhost") ]).body "have to be text"))

(* the console, its quick sign-in and its sessions: an app with accounts of its own (so signing in is asked for), in
   development, and nothing else that decides *)
let maya = Auth.user ~id:"1" ~name:"Maya" ~email:"maya@example.com" ~role:"admin" ()

let console ?(peer = "127.0.0.1") ?(meth = "GET") ?(body = "") ?(cookie = "") headers path =
  let headers = ("X-Lyn-Admin", "1") :: (if cookie = "" then headers else ("Cookie", cookie) :: headers) in
  (* a request of its own: nobody signed in yet *)
  Hashtbl.remove (Lyn.Ctx.current ()).data "user";
  C.handle (H.Request.make ~peer ~body ~headers meth ("/_lyn/admin" ^ path))

let quick ?peer headers = console ?peer ~meth:"POST" ~body:{|{"id":1}|} headers "/api/dev-login"
let schema ?peer ?cookie headers = (console ?peer ?cookie headers "/api/schema").status
let listed headers = Test.contains (console headers "/login").body "maya@example.com"

let cookie () =
  match List.find_map (fun (k, v) -> if k = "Set-Cookie" && String.starts_with ~prefix:"lyn_admin=" v then Some (List.hd (String.split_on_char ';' v)) else None) (Lyn.Ctx.current ()).headers with
  | Some c -> c
  | None -> raise (Test.Wrong "no lyn_admin cookie")

let forget_cookies () = let c = Lyn.Ctx.current () in c.headers <- List.filter (fun (k, _) -> k <> "Set-Cookie") c.headers

let with_accounts f =
  Auth.accounts (fun () -> [ maya ]);
  Auth.users (fun id -> if id = "1" then Some maya else None);
  Fun.protect ~finally:(fun () -> Auth.lister := None; Auth.finder := None) (fun () -> with_env "LYN_ENV" "development" f)

let () = Test.case "the console without a password stays here" (fun () ->
  with_env "LYN_ENV" "development" (fun () ->
      Test.same (C.mode ()) "dev-loopback";
      List.iter (fun (case, headers) -> Test.same (schema headers, case) (200, case)) local;
      List.iter (fun (case, headers) -> Test.same (schema headers, case) (403, case)) tunnels;
      set "LYN_ADMIN_HOSTS" "abc.example-tunnel.dev,myapp.test";
      Fun.protect ~finally:(fun () -> unset "LYN_ADMIN_HOSTS") (fun () ->
          let refused = console (List.assoc "its own name" tunnels) "/api/schema" in
          Test.same refused.status 403;
          Test.check "an allowed name isn't an allowed visitor" (Test.contains refused.body "X-Forwarded-For: 203.0.113.9");
          Test.same (schema [ ("Host", "myapp.test") ]) 200));
  (* with accounts of the app's but no password of the console's: its sign-in too is only for this computer *)
  with_accounts (fun () ->
      Test.same (C.mode (), C.login_required (), C.explicit_access ()) ("guarded", true, false);
      Test.same (List.map (fun (_, h) -> schema h) local |> List.sort_uniq compare) [ 401 ];
      Test.same (List.map (fun (_, h) -> schema h) tunnels |> List.sort_uniq compare) [ 403 ];
      Test.same (schema ~peer:"10.0.0.1" [ ("Host", "localhost") ]) 403))

let () = Test.case "the quick sign-in is only for this computer" (fun () ->
  with_accounts (fun () ->
      List.iter
        (fun (case, headers) ->
          Test.check ("listed: " ^ case) (listed headers);
          Test.same ((quick headers).status, case) (200, case))
        local;
      List.iter
        (fun hosts ->
          if hosts <> "" then set "LYN_ADMIN_HOSTS" hosts;
          Fun.protect ~finally:(fun () -> unset "LYN_ADMIN_HOSTS") (fun () ->
              List.iter
                (fun (case, headers) ->
                  forget_cookies ();
                  Test.check ("not listed: " ^ case) (not (listed headers));
                  Test.same ((quick headers).status, case) (403, case);
                  Test.check ("no session: " ^ case) (not (List.exists (fun (k, v) -> k = "Set-Cookie" && String.starts_with ~prefix:"lyn_admin=" v) (Lyn.Ctx.current ()).headers)))
                (tunnels @ [ ("DNS rebinding", [ ("Host", "evil.test") ]); ("a LAN name", [ ("Host", "192.168.1.5") ]); ("a name of the developer's", [ ("Host", "myapp.test") ]) ])))
        [ ""; "abc.example-tunnel.dev, evil.test, myapp.test, 192.168.1.5" ];
      Test.same (quick ~peer:"192.168.1.20" [ ("Host", "localhost"); ("X-Forwarded-For", "127.0.0.1") ]).status 403;
      Test.same (quick ~peer:"192.168.1.20" [ ("Host", "localhost") ]).status 403;
      (* the rule itself, not only the console's door in front of it *)
      let req ?(peer = "127.0.0.1") headers = H.Request.make ~peer ~headers "POST" "/_lyn/admin/api/dev-login" in
      Test.same (List.map (fun (_, h) -> C.quick_login (req h)) tunnels |> List.sort_uniq compare, C.quick_login (req ~peer:"192.168.1.20" [ ("Host", "localhost") ]), C.quick_login (req [ ("Host", "localhost") ]))
        ([ false ], false, true);
      Test.same (C.developer (req [ ("Host", "myapp.test") ]), C.developer (req (List.assoc "Host rewritten" tunnels))) (true, false);
      (* the developer at a name of their own: the sign-in page says where the quick sign-in works *)
      let says_localhost headers = Test.contains (console headers "/login").body {|"openAtLocalhost":true|} in
      set "LYN_ADMIN_HOSTS" "myapp.test,abc.example-tunnel.dev";
      Fun.protect ~finally:(fun () -> unset "LYN_ADMIN_HOSTS") (fun () ->
          Test.same (says_localhost [ ("Host", "myapp.test") ], says_localhost [ ("Host", "localhost") ], says_localhost (List.assoc "its own name" tunnels)) (true, false, false);
          Test.same ((quick [ ("Host", "myapp.test") ]).status, listed [ ("Host", "myapp.test") ]) (403, false);
          set "LYN_ADMIN_PASSWORD" "supersecret";
          Fun.protect ~finally:(fun () -> unset "LYN_ADMIN_PASSWORD") (fun () -> Test.same (says_localhost [ ("Host", "myapp.test") ]) false))))

let () = Test.case "the quick sign-in is off when something else decides" (fun () ->
  with_accounts (fun () ->
      List.iter
        (fun (name, value) ->
          set name value;
          Fun.protect ~finally:(fun () -> unset name) (fun () ->
              List.iter
                (fun (case, headers) ->
                  Test.check (name ^ ", not listed: " ^ case) (not (listed headers));
                  Test.same ((quick headers).status, name ^ ": " ^ case) (403, name ^ ": " ^ case))
                (local @ tunnels);
              (* the password itself still works, through a tunnel too, once its name is allowed: in development a
                 password doesn't stop another site's page from reaching this machine under a name of its own *)
              let login () = console ~meth:"POST" ~body:{|{"email":"admin","password":"supersecret"}|} ~peer:"127.0.0.1" (List.assoc "its own name" tunnels) "/api/login" in
              let refused = login () in
              Test.same (refused.status, name) (403, name);
              Test.check "says which name to allow" (Test.contains refused.body "does not answer to Host 'abc.example-tunnel.dev'. Add LYN_ADMIN_HOSTS=abc.example-tunnel.dev");
              Test.same (schema [ ("Host", "evil.test") ], schema [ ("Host", "localhost") ], schema [ ("Host", "127.0.0.1:8080") ], schema [ ("Host", "app.localhost") ]) (403, 401, 401, 401);
              set "LYN_ADMIN_HOSTS" "abc.example-tunnel.dev";
              Fun.protect ~finally:(fun () -> unset "LYN_ADMIN_HOSTS") (fun () ->
                  Test.same ((login ()).status, name) (200, name);
                  Test.same (schema ~cookie:(cookie ()) (List.assoc "its own name" tunnels)) 200;
                  Test.same (schema [ ("Host", "evil.test") ]) 403)))
        [ ("LYN_ADMIN_PASSWORD", "supersecret"); ("LYN_ADMIN_PASSWORD_HASH", Lyn.Crypto.hash_password "supersecret") ];
      (* a guard, or an authenticator *)
      Lyn.Admin.guard := Some (fun _ -> true);
      Fun.protect ~finally:(fun () -> Lyn.Admin.guard := None) (fun () -> Test.same (quick []).status 403);
      Lyn.Admin.authenticate (fun ~email:_ ~password:_ -> None);
      Fun.protect ~finally:(fun () -> Lyn.Admin.authenticator := None) (fun () -> Test.same (quick []).status 403));
  with_accounts (fun () -> with_env "LYN_ENV" "production" (fun () -> Test.same (quick []).status 403)));
  (* on a server, with a password: Host is checked only against the allowed names, if there are any; with a guard or an
     authenticator the same *)
  with_env "LYN_ENV" "production" (fun () ->
      set "LYN_ADMIN_PASSWORD" "supersecret";
      Fun.protect ~finally:(fun () -> unset "LYN_ADMIN_PASSWORD") (fun () ->
          Test.same (schema [ ("Host", "admin.example.com") ], schema [ ("Host", "evil.test") ]) (401, 401);
          set "LYN_ADMIN_HOSTS" "admin.example.com";
          Fun.protect ~finally:(fun () -> unset "LYN_ADMIN_HOSTS") (fun () ->
              Test.same (schema [ ("Host", "admin.example.com") ], schema [ ("Host", "evil.test") ], schema [ ("Host", "localhost") ], schema []) (401, 403, 403, 401))));
  (* on a server with only the app's accounts (no password of the console's, no guard): its names have to be allowed *)
  with_env "LYN_ENV" "production" (fun () ->
      Auth.users (fun _ -> None);
      Fun.protect ~finally:(fun () -> Auth.finder := None) (fun () ->
          let refused = console [ ("Host", "shop.example") ] "/api/schema" in
          Test.same (refused.status, schema [ ("Host", "localhost") ], schema [ ("Host", "203.0.113.4") ]) (403, 401, 401);
          Test.check "says which name to allow" (Test.contains refused.body "Add LYN_ADMIN_HOSTS=shop.example");
          set "LYN_ADMIN_HOSTS" "shop.example";
          Fun.protect ~finally:(fun () -> unset "LYN_ADMIN_HOSTS") (fun () -> Test.same (schema [ ("Host", "shop.example") ], schema [ ("Host", "shop.example:443") ]) (401, 401))));
  with_env "LYN_ENV" "development" (fun () ->
      Lyn.Admin.guard := Some (fun _ -> true);
      Fun.protect ~finally:(fun () -> Lyn.Admin.guard := None) (fun () ->
          Test.same (schema [ ("Host", "evil.test") ]) 200;
          set "LYN_ADMIN_HOSTS" "admin.example.com";
          Fun.protect ~finally:(fun () -> unset "LYN_ADMIN_HOSTS") (fun () -> Test.same (schema [ ("Host", "evil.test") ], schema [ ("Host", "admin.example.com") ]) (403, 200))))

let () = Test.case "a quick sign-in's session stays here" (fun () ->
  with_accounts (fun () ->
      let here = [ ("Host", "localhost") ] in
      forget_cookies ();
      Test.same (quick here).status 200;
      let c = cookie () in
      Test.check "the console's session only, not the app's" (not (List.exists (fun (k, v) -> k = "Set-Cookie" && String.starts_with ~prefix:"lyn_session=" v) (Lyn.Ctx.current ()).headers));
      Test.same (schema ~cookie:c here) 200;
      Test.same ((Option.get (C.session (H.Request.make ~headers:[ ("Cookie", c) ] "GET" "/"))).C.mark) "quick";
      Test.same (schema ~cookie:c (List.assoc "Host rewritten" tunnels)) 403;
      Test.same (schema ~cookie:c ~peer:"10.0.0.1" here) 403;
      Test.same (schema ~cookie:c here) 200;
      (* a password set since ends it *)
      set "LYN_ADMIN_PASSWORD" "supersecret";
      Fun.protect ~finally:(fun () -> unset "LYN_ADMIN_PASSWORD") (fun () -> Test.same (schema ~cookie:c here) 401);
      Test.same (schema ~cookie:c here) 401;
      (* one from before quick sessions were marked doesn't outlive the update *)
      Test.same (quick here).status 200;
      let c = cookie () in
      ignore (Sql.run "UPDATE lyn_admin_sessions SET mark = ''" []);
      Test.same (schema ~cookie:c here) 401);
  (* an authenticator's session has no mark either, and stays, also through a tunnel *)
  with_accounts (fun () ->
      Lyn.Admin.authenticate (fun ~email ~password -> if email = "maya@example.com" && password = "pw" then Some maya else None);
      Auth.finder := None;
      Fun.protect ~finally:(fun () -> Lyn.Admin.authenticator := None) (fun () ->
          forget_cookies ();
          Test.same (console ~meth:"POST" ~body:{|{"email":"maya@example.com","password":"pw"}|} [ ("Host", "localhost") ] "/api/login").status 200;
          let c = cookie () in
          Test.same ((Option.get (C.session (H.Request.make ~headers:[ ("Cookie", c) ] "GET" "/"))).C.mark) "";
          Test.same (schema ~cookie:c [ ("Host", "localhost") ], schema ~cookie:c (List.assoc "its own name" tunnels)) (200, 200))))

let () = Test.case "the small rules: white space, hex digits in capitals, quotes, brackets, a for without =, an empty Host" (fun () ->
  Test.same (List.map V.space [ ' '; '\t'; '\n'; '\r'; '\011'; '\012'; 'a' ]) [ true; true; true; true; true; true; false ];
  Test.same (List.map V.hex [ '0'; 'a'; 'F'; 'g' ]) [ true; true; true; false ];
  Test.same (List.map V.is_loopback [ "::FFFF:7F00:1"; "::ffff:127.0.0.1"; "::ffff:127.0.0"; "::ffff:10.0.0.1" ]) [ true; true; false; false ];
  Test.same (V.header_name "X-Real-IP2") "x-real-ip2";
  Test.same (V.trim_quotes "\t\"127.0.0.1\" ") "127.0.0.1";
  Test.same (List.map V.hop_address [ "127.0.0.1]"; "[::1"; "[::1]:80"; "[a]b]"; "[[::1]:80"; "x[1]" ]) [ "127.0.0.1]"; "[::1"; "::1"; "[a]b]"; "[[::1]:80"; "x[1]" ];
  Test.same (V.forwarded_for "for x;for\t=\n1.2.3.4") [ "1.2.3.4" ];
  Test.same (List.map (fun h -> V.asks_for_this_computer (H.Request.make ~headers:h "GET" "/")) [ [ ("Host", "  ") ]; []; [ ("Host", "example.com") ] ]) [ true; true; false ])
