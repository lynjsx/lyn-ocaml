(* Studio's and the Admin Console's guards, one input at a time: host names, origins, headers, addresses *)

module S = Lyn.Studio
module C = Lyn.Console
module H = Lyn.Http

let req ?(peer = "127.0.0.1") ?(meth = "GET") ?(body = "") headers = H.Request.make ~headers ~peer ~body meth "/"
let status (a : H.Response.t) = a.status
let ok () = H.Response.text "ok"

let () = Test.case "the name in a Host header" (fun () ->
  Test.same
    (List.map S.host_name [ ""; "  "; "LocalHost:8080"; "[::1]:3000"; "[::1]"; "[]"; "[::1"; "::1"; "fe80::1"; ":80"; "example.com"; "a.b:1"; "Ünï.test"; "localhost:80@evil.test"; "[::1].evil.test"; "[localhost]"; "[127.0.0.1]:80"; ".localhost"; "a b.localhost"; "a/.localhost"; "a.b:"; "a.b:x"; "1:2:3"; "[1::2::3]"; "::1%lo0" ])
    [ None; None; Some "localhost"; Some "::1"; Some "::1"; None; None; Some "::1"; Some "fe80::1"; None; Some "example.com"; Some "a.b"; Some "Ünï.test"; None; None; None; None; None; None; None; None; None; None; None; None ])

let () = Test.case "addresses" (fun () ->
  Test.same (List.map S.is_ipv4 [ "127.0.0.1"; "255.255.255.255"; "256.1.1.1"; "1.2.3"; "1..2.3"; "1234.1.1.1"; "a.b.c.d"; "1.2.3.4.5" ]) [ true; true; false; false; false; false; false; false ];
  Test.same (List.map S.is_ipv6 [ "::1"; "fe80::1"; "::ffff:127.0.0.1"; "g::1"; "example"; "" ]) [ true; true; true; false; false; false ];
  Test.same (List.map S.is_ip [ "10.0.0.1"; "::1"; "localhost" ]) [ true; true; false ])

let () = Test.case "the host names the developer allowed" (fun () ->
  Hashtbl.replace Lyn.Config.file "INSIDE_HOSTS" "a.test, B.test:8080,, [::2]:1";
  Test.same (S.names_allowed "INSIDE_HOSTS" [ "c.test"; " "; "a.test" ]) [ "::2"; "a.test"; "b.test"; "c.test" ];
  Test.same (S.names_allowed "INSIDE_NOTHING" []) [])

let () = Test.case "DNS rebinding: the Host header" (fun () ->
  let err ?(guarded = false) ?(extra = []) host = S.host_error ~env:"INSIDE_HOSTS" ~guarded ~extra ~what:"Lyn Studio" (req (match host with Some h -> [ ("Host", h) ] | None -> [])) in
  Test.same (err None) None;
  Test.same (err (Some "  ")) None;
  Test.same (List.map (fun h -> err (Some h)) [ "localhost:3000"; "app.localhost"; "10.0.0.1:80"; "[::1]:80"; "a.test"; "B.TEST" ]) [ None; None; None; None; None; None ];
  (match err (Some "evil.example:80") with
   | Some m -> Test.check "says which name, and how to allow it" (Test.contains m "'evil.example'" && Test.contains m "INSIDE_HOSTS=evil.example")
   | None -> Test.check "evil.example is refused" false);
  (match err (Some "[") with Some m -> Test.check "a name that isn't one is shown as it came" (Test.contains m "'['") | None -> Test.check "[ is refused" false);
  (* guarded: only the names allowed, and with none allowed the guard decides alone *)
  Test.check "guarded: localhost isn't enough" (err ~guarded:true (Some "localhost") <> None);
  Test.same (err ~guarded:true (Some "c.test") ~extra:[ "c.test" ]) None;
  Test.same (S.host_error ~env:"INSIDE_NOTHING" ~guarded:true ~extra:[] ~what:"x" (req [ ("Host", "anything.example") ])) None)

let () = Test.case "origins and ports" (fun () ->
  Test.same (List.map S.has_port [ "[::1]:80"; "[::1]"; "[::1"; "a:1"; "a"; "" ]) [ true; false; false; true; false; false ];
  Test.same
    (List.map S.origin_host [ "http://a"; "https://A/x"; "http://a:81/p"; "nope"; "http://"; "https://[::1]"; "HTTPS://b"; "ftp://c" ])
    [ Some "a:80"; Some "a:443"; Some "a:81"; None; None; Some "[::1]:443"; Some "b:443"; Some "c:80" ];
  Test.same [ S.with_port "a" "https://x"; S.with_port "a" "http://x"; S.with_port "a:1" "https://x"; S.with_port "[::1]" "HTTPS://x" ] [ "a:443"; "a:80"; "a:1"; "[::1]:443" ])

let () = Test.case "a request from another origin" (fun () ->
  let cross h = S.cross_origin (req h) in
  Test.same
    [ cross []; cross [ ("Origin", "null") ]; cross [ ("Origin", "http://localhost:8080"); ("Host", "localhost:8080") ]; cross [ ("Origin", "http://LOCALHOST"); ("Host", "localhost:80") ];
      cross [ ("Origin", "https://localhost"); ("Host", "localhost") ]; cross [ ("Origin", "http://evil.example"); ("Host", "localhost:8080") ]; cross [ ("Origin", "junk") ];
      cross [ ("Origin", "http://a") ]; cross [ ("Origin", "http://a:80"); ("Host", "a:8080") ] ]
    [ false; false; false; false; false; true; true; true; true ];
  Test.same (S.fetch_site (req [ ("Sec-Fetch-Site", " Same-Origin ") ])) (Some "same-origin");
  Test.same (S.fetch_site (req [])) None)

let () = Test.case "Studio's calls: the header, the site, the origin, the method" (fun () ->
  let call h = status (S.studio_call (req h) ok) in
  Test.same
    [ call []; call [ ("X-Lyn-Studio", "2") ]; call [ ("X-Lyn-Studio", "1"); ("Sec-Fetch-Site", "cross-site") ]; call [ ("X-Lyn-Studio", "1"); ("Sec-Fetch-Site", "same-site") ];
      call [ ("X-Lyn-Studio", "1"); ("Sec-Fetch-Site", "none") ]; call [ ("X-Lyn-Studio", "1"); ("Sec-Fetch-Site", "same-origin") ]; call [ ("X-Lyn-Studio", "1") ];
      call [ ("X-Lyn-Studio", "1"); ("Origin", "http://evil.example"); ("Host", "localhost") ] ]
    [ 403; 403; 403; 403; 200; 200; 200; 403 ];
  let m = S.mutation (req ~meth:"GET" [ ("X-Lyn-Studio", "1") ]) ok in
  Test.same (status m, H.Response.header m "Allow") (405, Some "POST");
  Test.same (status (S.mutation (req ~meth:"POST" [ ("X-Lyn-Studio", "1") ]) ok)) 200;
  let frame h = status (S.frame (req h) ok) in
  Test.same [ frame []; frame [ ("Sec-Fetch-Site", "cross-site") ]; frame [ ("Sec-Fetch-Site", "same-origin"); ("Origin", "http://evil.example"); ("Host", "localhost") ]; frame [ ("Sec-Fetch-Site", "same-origin") ] ] [ 403; 403; 403; 200 ])

let () = Test.case "the console's calls" (fun () ->
  let call h = Option.map status (C.admin_call (req h)) in
  Test.same
    [ call []; call [ ("X-Lyn-Admin", "1"); ("Sec-Fetch-Site", "cross-site") ]; call [ ("X-Lyn-Admin", "1"); ("Origin", "http://evil.example"); ("Host", "localhost") ];
      call [ ("X-Lyn-Admin", "1"); ("Sec-Fetch-Site", "none") ]; call [ ("X-Lyn-Admin", "1") ] ]
    [ Some 403; Some 403; Some 403; None; None ])

let () = Test.case "every answer of the console is kept to itself" (fun () ->
  let a = C.secured (H.Response.text "x") in
  Test.same
    (List.map (H.Response.header a) [ "Cache-Control"; "X-Content-Type-Options"; "X-Frame-Options"; "Cross-Origin-Resource-Policy"; "Referrer-Policy"; "Content-Security-Policy" ])
    [ Some "no-store"; Some "nosniff"; Some "DENY"; Some "same-origin"; Some "no-referrer"; Some "frame-ancestors 'none'" ];
  let page = C.secured (C.html (req []) "<p>x</p>") in
  Test.same (H.Response.header page "Content-Security-Policy") (Some C.csp);
  Test.same (C.html (req ~meth:"HEAD" []) "<p>x</p>").body "";
  let e = C.not_allowed "POST, DELETE" in
  Test.same (e.status, H.Response.header e "Allow") (405, Some "POST, DELETE"))

let () = Test.case "whose address it is, for counting: an IPv4 address whole, of an IPv6 address the first half" (fun () ->
  Test.same
    (List.map Lyn.Guard.network
       [ "192.0.2.7"; " 192.0.2.7 "; "192.0.2.7:4711"; "::ffff:192.0.2.7"; "[::FFFF:192.0.2.7]:80"; "2001:db8:1:2:3:4:5:6"; "2001:DB8:1:2::9"; "[2001:db8:1:2::9]:443"; "2001:db8:1:3::9"; "2001:db8::1"; "::1"; "1::"; "::";
         "1:2:3:4:5:6:7::"; "::2:3:4:5:6:7:8"; "::ffff:c000:207"; "unknown"; "" ])
    [ "192.0.2.7"; "192.0.2.7"; "192.0.2.7"; "192.0.2.7"; "192.0.2.7"; "2001:db8:1:2::/64"; "2001:db8:1:2::/64"; "2001:db8:1:2::/64"; "2001:db8:1:3::/64"; "2001:db8:0:0::/64"; "0:0:0:0::/64"; "1:0:0:0::/64"; "0:0:0:0::/64";
       "1:2:3:4::/64"; "0:2:3:4::/64"; "192.0.2.7"; "unknown"; "" ];
  (* so another address of the same network is no way round a limit *)
  let ask peer = Lyn.Ctx.run (fun _ -> Lyn.Request.Slot.set (req ~peer []); match Lyn.Guard.check "inside.counted" [ Lyn.Guard.Rate (2, 60) ] with () -> 200 | exception Lyn.Fail.Denied (s, _) -> s) in
  Test.same (List.map ask [ "2001:db8:1:2::1"; "2001:db8:1:2::2"; "2001:db8:1:2:3::"; "2001:db8:1:3::1"; "192.0.2.7"; "192.0.2.8"; "::ffff:192.0.2.7"; "192.0.2.7" ]) [ 200; 200; 429; 200; 200; 200; 200; 429 ])
