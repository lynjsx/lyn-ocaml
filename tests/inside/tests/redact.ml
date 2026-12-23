(* Text that the profiler keeps without reading it as JSON, a form or a page: what is secret in it is hidden all the
   same, whole or cut off *)

module P = Lyn.Profiler
module M = Lyn.Mask

let m = P.mask
let none = Hashtbl.create 1
let each f l = List.iter (fun (text, want) -> Test.same_text (f text) want) l
let stays f l = each f (List.map (fun t -> (t, t)) l)

let () = Test.case "secrets in JSON that is broken or cut off" (fun () ->
  each P.redact_json
    [ ({|{"password":"a b","x":1}|}, {|{"password":|} ^ m ^ {|,"x":1}|}); ({|{"password" : "a\"b\\", "x":1|}, {|{"password" : |} ^ m ^ {|, "x":1|}); ({|{"token":12345,"x":[1]}|}, {|{"token":|} ^ m ^ {|,"x":[1]}|});
      ({|{"apiKey":"cut o|}, {|{"apiKey":|} ^ m); ({|{"token":"a\|}, {|{"token":|} ^ m); ({|{"token":true}|}, {|{"token":|} ^ m ^ "}"); ({|{"pwd":["a","b"],"x":1}|}, {|{"pwd":[|} ^ m); ({|{"secret":{"a":1}}|}, {|{"secret":{|} ^ m);
      ({|{"fn":"f","args":["hunter2"]}|}, {|{"fn":"f","args":[|} ^ m); ({|{"a":{"token":"x"}}|}, {|{"a":{"token":|} ^ m ^ "}}") ];
  stays P.redact_json [ {|{"name":"Ann","list":[1,{"a":2}]}|}; {|"password"|}; {|"password":|}; {|{"password":}|}; {|{"password|}; {|["password", "x"]|}; ""; {|{"a":"password: x"}|} ])

let () = Test.case "secrets in forms and addresses" (fun () ->
  each P.redact_pairs
    [ ("password=a&x=1", "password=" ^ m ^ "&x=1"); ("x=1&api%5Fkey=a", "x=1&api%5Fkey=" ^ m); ("GET /a?token=abc;x=2 HTTP", "GET /a?token=" ^ m ^ ";x=2 HTTP"); ("see <a href=\"/x?token=t\">", "see <a href=\"/x?token=" ^ m ^ "\">");
      ("a token=b\tc", "a token=" ^ m ^ "\tc"); ("secret=" ^ String.make 9 'x', "secret=" ^ m) ];
  stays P.redact_pairs [ "x=1&y=2"; "password="; "password=&x=1"; "=a"; "password"; "mytext"; String.make 300 'a' ^ "token=x"; "x-token=" ] )

let () = Test.case "secrets in the parts of a form with files, and in the fields of a page" (fun () ->
  let part name value = "--b\r\nContent-Disposition: form-data; name=\"" ^ name ^ "\"\r\nX: y\r\n\r\n" ^ value ^ "\r\n" in
  each P.redact_fields
    [ (part "password" "hunter2\r\nand more" ^ part "x" "seen" ^ "--b--", part "password" m ^ part "x" "seen" ^ "--b--");
      ("name=\"token\"\n\nabc\n--b", "name=\"token\"\n\n" ^ m ^ "\n--b"); ("name=\"token\"\n\ncut o", "name=\"token\"\n\n" ^ m);
      ({|<input name="csrf_token" type="hidden" value="abc"><p>|}, {|<input name="csrf_token" type="hidden" value="|} ^ m ^ {|"><p>|}); ({|<meta name="api_key" content="abc">|}, {|<meta name="api_key" content="|} ^ m ^ {|">|});
      ({|<input name="password" value="cut o|}, {|<input name="password" value="|} ^ m) ];
  stays P.redact_fields [ part "note" "a"; {|<input name="password">|}; {|<input name="password" value="">|}; {|name="password|}; {|name="password"|}; "name=\"password\"\r\nX: y"; {|filename="password" value="x"|}; {|_name="password" value="x"|}; {|1name="password" value="x"|}; {|<input value="x" name="title">|} ])

let () = Test.case "password hashes and signed tokens" (fun () ->
  each P.redact_tokens
    [ ("$2y$10$abc./def x", m ^ " x"); ("<b>$argon2id$v=19$m=1$a$b</b>", "<b>" ^ m ^ "</b>"); ("'$lyn$pbkdf2$1$a$b'", "'" ^ m ^ "'"); ("Bearer eyJhbGc.eyJzdWI.s-i_g;", "Bearer " ^ m ^ ";"); ("eyJa.b.", m) ];
  stays P.redact_tokens [ "$5 and $2"; "costs $"; "eyJ"; "eyJabc"; "eyJabc.def"; "eyJ.a.b"; "eyJa..b"; "keyJa.b.c"; "_eyJa.b.c"; "1eyJa.b.c" ])

let () = Test.case "a request's own secrets, wherever they stand and however they are written" (fun () ->
  let s = Hashtbl.create 4 in
  P.collect s (Obj [ ("password", Str "a b/\"c&"); ("token", Arr [ Str "in a list"; Int 12345678L ]); ("user", Obj [ ("secret", Str "within") ]); ("pin_key", Str "123"); ("name", Str "Ann B") ]);
  each (P.forget s)
    [ ("x a b/\"c& y", "x " ^ m ^ " y"); (Lyn.Http.url_encode "a b/\"c&", m); ({|a b/\"c&|}, m); (Lyn.Html.escape "a b/\"c&", m); ("in+a+list", m); ("in%20a%20list", m); ("within", m) ];
  stays (P.forget s) [ "Ann B"; "123"; "" ];
  Test.same_text (P.redact_text none {|{"password":"x"} token=y name="pwd" value="z"> $2b$1|}) (Printf.sprintf {|{"password":%s} token=%s name="pwd" value="%s"> %s|} m m m m))

let () = Test.case "names and values with secrets, one at a time" (fun () ->
  Test.same (List.map M.sensitive [ "ssn"; "SSN"; "user_ssn"; "ssn2"; "className"; "classNameSsn"; "lesson"; "passssn ssn"; "API-Key"; "api_key"; "Private Key"; "sort_key"; "keyboard"; "" ])
    [ true; true; true; true; false; false; false; true; true; true; true; true; false; false ];
  Test.same (List.map (M.cut 3) [ "abc"; "abcd"; "é☕😀"; "é☕😀x" ]) [ "abc"; "abc…"; "é☕😀"; "é☕😀…" ];
  each M.message
    [ ("A:b@c", M.hidden ^ "@c"); ("pwd='a b';x", "pwd=" ^ M.hidden ^ ";x"); ("PWD=\"a\" b", "PWD=" ^ M.hidden ^ " b"); ("pwd=a)b", "pwd=" ^ M.hidden ^ ")b") ];
  stays M.message [ "épwd=x"; "9pwd=x"; "_pwd=x"; "pwd"; "pwd ="; "p"; "x@"; "a:b"; "'x'@y" ])
