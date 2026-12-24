(* What Studio shows of an error, a job's message, an address: without secrets (lib/mask.ml), one case each of the
   contract's (docs/studio-api.md in lyn-php) *)

module M = Lyn.Mask

let dots = "••••••••"
let set k v = Hashtbl.replace Lyn.Config.file k v
let unset k = Hashtbl.remove Lyn.Config.file k
let each l = List.iter (fun (text, want) -> Test.same_text (M.message text) want) l
let stays l = each (List.map (fun t -> (t, t)) l)

let () = Test.case "addresses: what is before the last @" (fun () ->
  each
    [ ("connect redis://app:S3cr/et@1@host:6379/0 failed", "connect redis://" ^ dots ^ "@host:6379/0 failed"); ("app:S3cr/et@1@host", dots ^ "@host"); ("(app:S3cr/et@1@host)", "(" ^ dots ^ "@host)");
      ({|{"url":"app:s3cret@host"}|}, {|{"url":"|} ^ dots ^ {|@host"}|}); ("dsn=':secret@host'", "dsn='" ^ dots ^ "@host'"); ("dsn=\":secret@host\"", "dsn=\"" ^ dots ^ "@host\""); ("://a:b@c", "://" ^ dots ^ "@c");
      ("a\nhttp://u:p@h/x\tb", "a\nhttp://" ^ dots ^ "@h/x\tb"); ("mongodb://token@host", "mongodb://" ^ dots ^ "@host"); ({|["a:b","c:d@e"]|}, {|["|} ^ dots ^ {|@e"]|}) ];
  stays
    [ "ann@x.example"; "Ann <ann@x.example> said: no"; {|{"id":7,"to":"ann@x.example"}|}; {|"{\"id\":7,\"to\":\"ann@x.example\"}"|}; "http://example.com/a:b"; "a:@b"; "@"; ""; "12:30"; "to: ann@x.example"; "a: b@c" ])

let () = Test.case "secrets in an address, and in an address in it, however often it is encoded" (fun () ->
  let url s want = Test.same_text (M.url s) want in
  url "/a?page=1#token=x" "/a?page=1#token=x";
  url "/a?api_key=1&x=1&reset%5Ftoken=2" ("/a?api_key=" ^ dots ^ "&x=1&reset%5Ftoken=" ^ dots);
  url "/a?token=&b" "/a?token=&b";
  url "<a href=\"/a?x=1&amp;token=abc\">token=abc</a>" ("<a href=\"/a?x=1&amp;token=" ^ dots ^ "\">token=abc</a>");
  let deep n = List.fold_left (fun s _ -> Lyn.Http.url_encode s) "/x?a=1&token=abc" (List.init n Fun.id) in
  List.iter (fun next -> url ("/login?next=" ^ next ^ "&b=2") ("/login?next=" ^ dots ^ "&b=2"))
    [ "/x?token=abc"; "%2Fx%3Ftoken%3Dabc"; "%252Fx%253Fa%253D1%2526token%253Dabc"; "/x?a=1%26token=abc"; deep 1; deep 2; deep 3; deep 4; deep 7; "http://a:PW@h/"; "http%3A%2F%2Fa%3APW%40h%2F" ];
  List.iter (fun next -> url ("/login?next=" ^ next ^ "&b=2") ("/login?next=" ^ next ^ "&b=2")) [ "/x?page=2"; "%2Fx%3Fpage%3D2"; "%25252Fx%25253Fpage%25253D2"; "100%25"; "a%"; "%2Ftoken%3Dabc"; "/x?token="; "ann@x.example"; "http://h/@ann"; "a%20b" ];
  Test.same (Option.map (List.sort_uniq compare) (M.held "/x?token=abc&page=2")) (Some [ "abc" ]);
  Test.same (Option.map (List.sort_uniq compare) (M.held "http://a:P%40W@h/")) (Some [ "P%40W"; "P@W" ]);
  Test.same (M.held (deep 7), M.held "plain") (None, Some []);
  each [ ("GET /login?next=%2Freset%3Ftoken%3Dabc failed", "GET /login?next=" ^ dots ^ " failed"); ("no answer from https://h/x?api_key=K1&page=2", "no answer from https://h/x?api_key=" ^ dots ^ "&page=2"); ("%2Freset%3Ftoken%3Dabc", dots) ];
  stays [ "SELECT * FROM t WHERE a=1 AND b LIKE '%x%'"; "50% of token = x"; "/orders?page=2&sort=name" ])

let () = Test.case "password= and the like" (fun () ->
  each
    [ ("host=h password=s3cret;user=u", "host=h password=" ^ dots ^ ";user=u"); ("PWD = 'a b' x", "PWD = " ^ dots ^ " x"); ("passwd=\"a b", "passwd=" ^ dots); ("(pwd=x)", "(pwd=" ^ dots ^ ")"); ("a,password=b,c", "a,password=" ^ dots ^ ",c") ];
  stays [ "password"; "password="; "password= "; "mypwd=x"; "the password is wrong"; "pwdx=1"; "passwordless=yes" ])

let () = Test.case "the settings that are secret" (fun () ->
  let here = Sys.getcwd () in
  let l = [ ("INSIDE_SECRET", "hunter22"); ("INSIDE_TOKEN", "a b/c?d"); ("INSIDE_PLAIN_NAME", "visible"); ("INSIDE_KEY", "abc"); ("PWD", here); ("SSH_AUTH_SOCK", "/tmp/agent.7"); ("INSIDE_KEY_DIR", here); ("INSIDE_KEY_FILE", "/no/such/key") ] in
  List.iter (fun (k, v) -> set k v) l;
  Fun.protect ~finally:(fun () -> List.iter (fun (k, _) -> unset k) l) (fun () ->
      each
        [ ("it was hunter22, hunter22x", "it was " ^ dots ^ ", " ^ dots ^ "x"); ("a b/c?d", dots); ("a%20b%2Fc%3Fd", dots); ("read /no/such/key", "read " ^ dots) ];
      stays [ "visible abc"; here ^ "/ui/a.lyno"; "/tmp/agent.7"; "hunter2" ]);
  Unix.putenv "INSIDE_ENV_PASSWORD" "from-the-shell";
  each [ ("x from-the-shell", "x " ^ dots) ];
  Unix.putenv "INSIDE_ENV_PASSWORD" "";
  Test.same (List.map M.secret_key [ "APP_KEY"; "stripe_secret"; "MAIL_FROM"; "DATABASE" ]) [ true; true; false; false ])

let () = Test.case "bytes that aren't text, and long ones" (fun () ->
  Test.same_text (M.message "a\xffb") "a\u{FFFD}b";
  Test.same_text (M.message (String.make 1000 'x')) (String.make 1000 'x');
  Test.same_text (M.message (String.make 1001 'x')) (String.make 1000 'x' ^ "…");
  Test.same_text (M.cut 2 "é☕😀") "é☕…";
  Test.same_text (M.cut_bytes 4 "é☕😀") "é…";
  Test.same (M.start 4 "é☕😀") ("é…", true);
  Test.same (M.start 9 "é☕😀") ("é☕😀", false);
  Test.same (M.start 1 "\xff\xff\xff\xff\xff\xff\xff") ("…", true);
  (* 12 MB are cut before they are looked at, and the password at the start is gone all the same *)
  let t = Sys.time () in
  Test.check "the start only" (String.starts_with ~prefix:("redis://" ^ dots ^ "@h ") (M.message ("redis://a:b@h " ^ String.make 12_000_000 '\xff')));
  Test.check "at once" (Sys.time () -. t < 1. || Sys.getenv_opt "BISECT_FILE" <> None);
  Test.same_text (M.secrets (String.make 2000 'x')) (String.make 2000 'x'))

let () = Test.case "what an exception says" (fun () ->
  Test.same (List.map M.error [ Failure "a:b@c"; Invalid_argument "x"; Sys_error "y"; Lyn.Fail.Refused "no"; Lyn.Fail.Denied (403, "not you"); Unix.Unix_error (ENOENT, "open", "/a"); Unix.Unix_error (EPIPE, "write", ""); Not_found ])
    [ dots ^ "@c"; "x"; "y"; "no"; "not you"; "/a: No such file or directory"; "write: Broken pipe"; "Not_found" ])
