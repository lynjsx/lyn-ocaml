(* The Admin Console from inside (Console.handle): its panels of every kind, running them, who gets in, the
   Access Control tab's calls, and the quick sign-in of development *)

module C = Lyn.Console
module A = Lyn.Admin
module H = Lyn.Http
module G = Lyn.Guard

let send ?(meth = "GET") ?(peer = "127.0.0.1") ?(headers = [ ("Host", "localhost"); ("X-Lyn-Admin", "1") ]) ?(body = "") path =
  let a = C.handle (H.Request.make ~peer ~body ~headers meth ("/_lyn/admin" ^ path)) in
  (a.status, (match Json.parse a.body with Ok j -> j | Error _ -> Json.Str a.body), a)

let api ?meth ?body p = let s, j, _ = send ?meth ?body ("/api/" ^ p) in (s, j)
let status (s, _) = s
let body (_, j) = j
let err (_, j) = Json.get_string j "error"
let says part r = Test.contains (err r) part
let set_user u = Lyn.Auth.Slot.set u
let boss = Auth.user ~id:"b1" ~name:"Boss" ~email:"boss@example.com" ~role:"admin" ~permissions:[ "*" ] ()
let with_env k v f = let old = Sys.getenv_opt k in Unix.putenv k v; Fun.protect ~finally:(fun () -> Unix.putenv k (Option.value ~default:"" old)) f

exception Odd

let eq what a b = Test.check what (a = b)

let () =
  let run = ref [] in
  let ok v = fun (r : H.Request.t) -> run := r.query; v in
  A.add "Shop.orders" ~group:"Shop" ~kind:"query" ~title:"Orders" ~order:1 ~guards:[ G.Permission "orders.see" ] ~params:[ ("search", "string option", false); ("page", "int", true) ]
    ~view:"table" ~description:"All orders" ~icon:"cart" ~columns:[ "Number"; "Total" ] ~source:"shop.ml:3" (ok (A.table [ "Number"; "Total" ] [ [ "1"; "9.50" ]; [ "2" ] ]));
  A.add "Shop.totals" ~group:"shop" ~kind:"query" ~title:"Totals" ~order:2 ~guards:[] ~params:[] ~view:"stats" (ok (A.stats [ ("Orders", "2") ]));
  A.add "Shop.chart" ~group:"Shop" ~kind:"query" ~title:"Chart" ~order:3 ~guards:[ G.Auth ] ~params:[] ~view:"chart" (ok (A.chart [ ("Mon", 1.5) ]));
  A.add "Shop.log" ~group:"Shop" ~kind:"query" ~title:"Log" ~order:4 ~guards:[ G.Rate (5, 60) ] ~params:[] ~view:"log" (ok (A.text "line"));
  A.add "Shop.detail" ~group:"Shop" ~kind:"query" ~title:"Detail" ~order:5 ~guards:[ G.Public ] ~params:[ ("id", "int", false) ] ~view:"detail" (ok (A.detail [ ("Id", "1") ]));
  A.add "Users.invite" ~group:"Users" ~kind:"action" ~title:"Invite" ~order:6 ~guards:[ G.Role "admin" ] ~params:[ ("email", "string", true); ("admin", "bool", false); ("score", "float", false); ("tags", "string list", false) ]
    ~view:"form" ~confirm:"Invite?" (fun r ->
      match List.assoc_opt "email" r.query with
      | Some "refused" -> raise (Lyn.Fail.Refused "email: is not an address")
      | Some "long" -> raise (Lyn.Fail.Refused "this message has no field before its colon because it is long: so")
      | Some "missing" -> raise Lyn.Fail.Not_found_page
      | Some "denied" -> raise (Lyn.Fail.Denied (409, "Not now"))
      | Some "odd" -> raise Odd
      | _ -> A.done_ "Invited");
  A.add "Users.import" ~group:"Users" ~kind:"action" ~title:"Import" ~order:7 ~guards:[ G.Permission "users.import" ] ~params:[ ("csv", "string", true) ] ~view:"import" (ok (A.json (Json.Int 3L)));
  A.add "Users.purge" ~group:"Users" ~kind:"action" ~title:"Purge" ~order:8 ~guards:[ G.Permission "users.purge" ] ~params:[] (ok (A.done_ "Purged"));
  A.add "Misc.odd" ~group:"Misc" ~kind:"query" ~title:"Odd" ~order:9 ~guards:[] ~params:[] ~view:"nonsense" (ok (A.text "?"));
  A.register "reports.export" ~group:"Reports" ~title:"Export" ~view:"action" ~permission:"reports.run" ~params:[ ("from", "string", false) ] (fun args -> A.text (String.concat "," (List.map fst args)));
  A.group "shop" ~icon:"store" ~order:0 ~description:"The shop" ();
  A.group "Reports" ()

let () = Test.case "what a panel gives, as the console shows it; CSV" (fun () ->
  Test.same (A.to_json (A.table [ "A"; "B" ] [ [ "1"; "2"; "3" ]; [ "x" ] ])) (Json.Arr [ Obj [ ("A", Str "1"); ("B", Str "2") ]; Obj [ ("A", Str "x"); ("B", Str "") ] ]);
  Test.same (List.map A.to_json [ A.text "t"; A.done_ "d"; A.json Null ]) [ Json.Str "t"; Obj [ ("message", Str "d") ]; Null ];
  Test.same (A.csv "\xEF\xBB\xBF name ,email\r\n\"Ann, A\",\"a\"\"b\"\n\"multi\nline\",x,extra\nonly\n\n") [ [ ("name", "Ann, A"); ("email", "a\"b") ]; [ ("name", "multi\nline"); ("email", "x") ]; [ ("name", "only"); ("email", "") ] ];
  Test.same (A.csv "", A.csv "a,b", A.csv "a\n1") ([], [], [ [ ("a", "1") ] ]);
  Test.check "a panel made in code says who may use it" (match A.register "x" ~group:"g" ~title:"t" (fun _ -> A.text "") with _ -> false | exception Invalid_argument m -> Test.contains m "~permission"))

let () = Test.case "the schema: groups, kinds of panels, their fields" (fun () ->
  A.protect (fun _ -> true);
  set_user (Some boss);
  Fun.protect ~finally:(fun () -> A.guard := None; set_user None) (fun () ->
      let s = body (api "schema") in
      Test.same (Json.get_string s "mode", Json.get s "loggedIn") ("guarded", Some (Json.Bool true));
      Test.same (List.map (fun g -> (Json.get_string g "name", Json.get_int g "count")) (Json.get_array s "groups")) [ ("shop", 5); ("Users", 3); ("Misc", 1); ("Reports", 1) ];
      let shop = List.hd (Json.get_array s "groups") in
      Test.same (Json.get_string shop "icon", Json.get_string shop "description", Json.get_string shop "slug") ("store", "The shop", "shop");
      let item id = List.find (fun i -> Json.get_string i "id" = id) (Json.get_array s "items") in
      let orders = item "admin_rpc:Shop.orders" in
      Test.same (Json.get_string orders "ability", Json.get orders "autoLoad", Json.get_string orders "submitLabel", Json.get_string orders "icon") ("orders.see", Some (Json.Bool false), "Load", "cart");
      Test.same (List.map (fun p -> (Json.get_string p "input", Json.get p "step")) (Json.get_array orders "params")) [ ("text", Some Json.Null); ("number", Some (Json.Str "1")) ];
      Test.same (Json.get_array orders "attributes") [ Json.Str "[@admin]"; Str {|[@permission "orders.see"]|} ];
      let labels = List.map (fun id -> Json.get_string (item id) "submitLabel") [ "admin_rpc:Shop.totals"; "admin_rpc:Shop.chart"; "admin_rpc:Shop.log"; "admin_rpc:Shop.detail"; "admin_rpc:Users.invite"; "admin_rpc:Users.import"; "admin_rpc:Users.purge"; "admin_rpc:Misc.odd" ] in
      Test.same labels [ "Fetch"; "Fetch"; "Load"; "Fetch"; "Submit"; "Import CSV"; "Run Action"; "Execute" ];
      Test.same (Json.get (item "admin_rpc:Shop.totals") "autoLoad", Json.get (item "admin_rpc:Shop.totals") "icon", Json.get (item "admin_rpc:Shop.totals") "ability") (Some (Json.Bool true), Some (Json.Str ""), Some Json.Null);
      Test.same (Json.get_string (item "admin_rpc:Shop.totals") "groupSlug", Json.get_string (item "admin_rpc:Misc.odd") "groupSlug") ("shop", "misc");
      let invite = item "admin_rpc:Users.invite" in
      Test.same (Json.get_string invite "confirm", List.map (fun p -> Json.get_string p "input") (Json.get_array invite "params")) ("Invite?", [ "email"; "checkbox"; "number"; "json" ]);
      Test.same (Json.get_array (item "admin_rpc:Shop.chart") "attributes", Json.get_array (item "admin_rpc:Shop.log") "attributes", Json.get_array (item "admin_rpc:Shop.detail") "attributes")
        ([ Json.Str "[@admin]"; Str "[@auth]" ], [ Json.Str "[@admin]"; Str "[@rate_limit 5, 60]" ], [ Json.Str "[@admin]"; Str "[@public]" ]);
      Test.same (Json.get_array (item "admin_rpc:Users.invite") "attributes") [ Json.Str "[@admin]"; Str {|[@role "admin"]|} ];
      Test.same (List.map (fun p -> Json.get_string p "input") (Json.get_array (item "admin_rpc:Users.import") "params")) [ "textarea" ];
      Test.same (Json.get_string (item "registered:reports.export") "discovery", Json.get_array (item "registered:reports.export") "attributes") ("registered", [ Json.Str {|[@permission "reports.run"]|} ]);
      Test.same (Json.get_string (item "admin_rpc:Misc.odd") "type") "custom";
      let by = match Json.get (Option.get (Json.get s "counts")) "byType" with Some (Obj l) -> List.map fst l | _ -> [] in
      Test.same (List.sort compare by) [ "action"; "chart"; "custom"; "detail"; "form"; "import"; "log"; "stats"; "table" ]))

let () = Test.case "running a panel" (fun () ->
  A.protect (fun _ -> true);
  set_user (Some boss);
  Fun.protect ~finally:(fun () -> A.guard := None; set_user None) (fun () ->
      let invoke b = api ~meth:"POST" ~body:b "invoke" in
      Test.same (status (api "invoke"), status (invoke "nope"), status (invoke "{}"), status (invoke {|{"id":"  "}|}), status (invoke {|{"id":"nothing"}|})) (405, 400, 400, 400, 404);
      let r = invoke {|{"id":"admin_rpc:Shop.orders","args":{"search":"","page":2,"other":"x"}}|} in
      Test.same (status r, Json.get (body r) "result") (200, Some (Json.Arr [ Obj [ ("Number", Str "1"); ("Total", Str "9.50") ]; Obj [ ("Number", Str "2"); ("Total", Str "") ] ]));
      let r = invoke {|{"id":"admin_rpc:Shop.orders","args":{"search":"x"}}|} in
      Test.same (status r, err r, Json.get (body r) "errors") (422, "Page: is required", Some (Json.Obj [ ("page", Arr [ Str "is required" ]) ]));
      let inv email = invoke (Printf.sprintf {|{"id":"admin_rpc:Users.invite","args":{"email":%S,"admin":true,"score":1.5,"tags":["a"],"none":null}}|} email) in
      Test.same (status (inv "a@b.c"), Json.get (body (inv "a@b.c")) "result") (200, Some (Json.Obj [ ("message", Str "Invited") ]));
      Test.same (status (inv "refused"), Json.get (body (inv "refused")) "errors") (422, Some (Json.Obj [ ("email", Arr [ Str "is not an address" ]) ]));
      Test.same (Json.get (body (inv "long")) "errors") (Some (Json.Obj []));
      Test.same (status (inv "missing"), status (inv "denied"), err (inv "denied")) (422, 409, "Not now");
      Test.same (status (inv "odd"), err (inv "odd")) (500, "Internal Server Error");
      Test.same (Json.get (body (invoke {|{"id":"registered:reports.export","args":{"a":"1","b":2,"c":""}}|})) "result") (Some (Json.Str "a,b"));
      (* the panel's guards: a rate limit; [@auth] with nobody signed in *)
      Test.same (List.init 6 (fun _ -> status (invoke {|{"id":"admin_rpc:Shop.log"}|}))) [ 200; 200; 200; 200; 200; 429 ];
      set_user None;
      Test.same (status (invoke {|{"id":"admin_rpc:Shop.chart"}|})) 403;
      (* and a user without the panel's permission *)
      set_user (Some (Auth.user ~id:"c1" ~name:"Clerk" ~role:"clerk" ~permissions:[ "orders.see" ] ()));
      Test.same (status (invoke {|{"id":"admin_rpc:Users.purge"}|}), status (invoke {|{"id":"admin_rpc:Shop.orders","args":{"page":1}}|})) (403, 200)))

let () = Test.case "who gets in: a guard, sign-in, the panels one may use" (fun () ->
  let page ?(headers = [ ("Host", "localhost") ]) p = let s, _, a = send ~headers p in (s, a.body) in
  (* nothing set up, and not development: nobody *)
  eq "step 1" (status (api "schema")) 403;
  A.protect (fun r -> match H.Request.header r "x-office" with Some "1" -> true | Some "boom" -> raise Odd | _ -> false);
  Fun.protect ~finally:(fun () -> A.guard := None) (fun () ->
      eq "step 2" (status (api "schema")) 403;
      let s, html = page "" in
      Test.check "the guard's page" (s = 403 && Test.contains html "rejected by the configured admin guard");
      eq "step 3" (fst (page ~headers:[ ("Host", "localhost"); ("X-Office", "boom") ] "")) 403;
      eq "step 4" (fst (page ~headers:[ ("Host", "localhost"); ("X-Office", "1") ] "")) 200;
      eq "step 5" (fst (page ~headers:[ ("Host", "localhost"); ("X-Office", "1") ] "/elsewhere")) 404;
      let s, _, _ = send ~meth:"POST" ~headers:[ ("Host", "localhost"); ("X-Office", "1") ] "" in
      Test.same s 405;
      eq "step 6" (fst (page ~headers:[ ("Host", "office.example"); ("X-Office", "1") ] "")) 200;
      A.allow_hosts [ "office.example" ];
      Fun.protect ~finally:(fun () -> A.hosts := []) (fun () ->
          eq "step 7" (List.map (fun h -> fst (page ~headers:[ ("Host", h); ("X-Office", "1") ] "")) [ "office.example"; "evil.example" ]) [ 200; 403 ]));
  (* sign-in set up: a guest gets the login page, or 401 *)
  Hashtbl.replace Lyn.Config.file "LYN_ADMIN_PASSWORD" "pw";
  Fun.protect ~finally:(fun () -> Hashtbl.remove Lyn.Config.file "LYN_ADMIN_PASSWORD") (fun () ->
      eq "step 8" (status (api "schema")) 401;
      let s, html = page "" in
      Test.check "the login page" (s = 200 && Test.contains html "__LOGIN_JSON__" = false && Test.contains html "<form" || Test.contains html "login");
      eq "step 9" (fst (page ~headers:[ ("Host", "localhost"); ("Accept", "application/json") ] "")) 401;
      eq "step 10" (fst (page "/login"), (let s, _, _ = send ~meth:"POST" "/login" in s)) (200, 405);
      (* signed in: a panel without guards is anyone's; with none of those, nothing to use *)
      set_user (Some (Auth.user ~id:"n1" ~name:"Nobody" ~role:"guest" ()));
      eq "a panel without guards" (status (api "schema")) 200;
      let panels = !A.panels in
      A.panels := List.filter (fun (p : A.panel) -> List.exists (function G.Permission _ | G.Role _ -> true | _ -> false) p.guards) panels;
      Fun.protect ~finally:(fun () -> set_user None; A.panels := panels) (fun () ->
          eq "step 11" (status (api "schema")) 403;
          let s, html = page "" in
          Test.check "the forbidden page" (s = 403 && Test.contains html "no admin panel it may use")));
  (* the console's own API: the header, and its endpoints *)
  A.protect (fun _ -> true);
  Fun.protect ~finally:(fun () -> A.guard := None) (fun () ->
      let s, _, _ = send ~headers:[ ("Host", "localhost") ] "/api/schema" in
      Test.same s 403;
      eq "step 12" (status (api "nothing"), status (api ~meth:"POST" "schema"), status (api "docs"), status (api ~meth:"POST" "docs")) (404, 405, 200, 405);
      Test.check "the docs are the console's own" (Json.get_array (body (api "docs")) "sections" <> [])))

let () = Test.case "Access Control: who may, what they may hand out" (fun () ->
  A.protect (fun _ -> true);
  Fun.protect ~finally:(fun () -> A.guard := None; set_user None) (fun () ->
      set_user (Some (Auth.user ~id:"c2" ~name:"Clerk" ~role:"clerk" ()));
      Test.check "not for everyone" (says "Access Control is for administrators" (api "rbac"));
      set_user (Some boss);
      let st = body (api "rbac") in
      Test.same (Json.get st "dbAvailable", status (api ~meth:"POST" ~body:"{}" "rbac")) (Some (Json.Bool true), 405);
      Test.check "the console's own permission is in the catalog" (List.exists (fun p -> Json.get_string p "key" = "admin.rbac") (Json.get_array st "permissions"));
      Test.check "and the panels'" (List.exists (fun p -> Json.get_string p "key" = "orders.see") (Json.get_array st "permissions"));
      let perm = api ~meth:"POST" ~body:{|{"key":"invoices.export","label":"","category":"","description":"d"}|} "rbac/permissions" in
      Test.same (status perm, status (api ~meth:"POST" ~body:{|{"key":"bad key"}|} "rbac/permissions")) (200, 422);
      Test.same (status (api ~meth:"POST" ~body:"nope" "rbac/permissions"), status (api ~meth:"PUT" ~body:"{}" "rbac/permissions")) (400, 405);
      let role = body (api ~meth:"POST" ~body:{|{"name":"Exporters","slug":"exp","permissions":["invoices.export",3]}|} "rbac/roles") in
      let rid = Json.get_int (Option.get (Json.get role "role")) "id" in
      let group = body (api ~meth:"POST" ~body:(Printf.sprintf {|{"name":"Team","roleIds":[%d],"memberIds":["u9",7]}|} rid) "rbac/groups") in
      let gid = Json.get_int (Option.get (Json.get group "group")) "id" in
      (* a body that isn't an object is 400; a field of the wrong type 422, naming it *)
      let post b what = api ~meth:"POST" ~body:b ("rbac/" ^ what) in
      Test.same (status (post "[1]" "roles"), status (post "1" "groups"), status (post "\"x\"" "permissions")) (400, 400, 400);
      Test.same (err (post {|{"name":["x"]}|} "roles"), err (post {|{"name":"T","permissions":"a.b"}|} "roles"), err (post {|{"name":"T","permissions":[{"k":1}]}|} "roles"))
        ("name: has to be a text", "permissions: has to be a list", "permissions: has to be a list of texts or numbers");
      Test.same (err (post {|{"name":"T","roleIds":[1,"x"]}|} "groups"), err (post {|{"name":"T","roleIds":"1"}|} "groups"), err (post {|{"name":"T","memberIds":{}}|} "groups"))
        ("roleIds: has to be a positive whole number", "roleIds: has to be a list of ids", "memberIds: has to be a list");
      Test.same (err (post {|{"id":-1,"name":"T"}|} "roles"), err (post {|{"id":1.5,"name":"T"}|} "groups"), err (post {|{"key":{"a":1}}|} "permissions"))
        ("id: has to be a positive whole number", "id: has to be a positive whole number", "key: has to be a text");
      Test.same (status (post {|{"name":"T","roleIds":[99999999999999]}|} "groups")) 422;
      (* who has what: a user that is there *)
      Auth.accounts (fun () -> [ Auth.user ~id:"u9" ~name:"Una" ~role:"clerk" (); Auth.user ~id:"7" ~name:"Seven" ~role:"clerk" () ]);
      Fun.protect ~finally:(fun () -> Auth.lister := None) (fun () ->
          let i = body (api "rbac/inspect?userId=u9&check=invoices.export") in
          Test.same (Json.get (Option.get (Json.get i "check")) "allowed", List.length (Json.get_array i "groups")) (Some (Json.Bool true), 1);
          let i = body (api "rbac/inspect?userId=7") in
          Test.same (Json.get_array i "roles" <> [], Json.get i "check") (true, None);
          (* a role whose slug is the user's own role column: that is where it comes from *)
          Test.same (status (post {|{"name":"Clerks","slug":"clerk"}|} "roles")) 200;
          let i = body (api "rbac/inspect?userId=7") in
          Test.same
            (List.map (fun r -> (Json.get_string r "slug", List.map (function Json.Str s -> s | _ -> "?") (Json.get_array r "sources"))) (Json.get_array i "roles"))
            [ ("exp", [ "group: Team" ]); ("clerk", [ "user.role (clerk)" ]) ];
          Test.same (api "rbac/inspect?userId=nobody") (404, Json.Obj [ ("ok", Bool false); ("error", Str "No user has the id nobody") ]));
      Test.same (status (api "rbac/inspect"), status (api ~meth:"POST" "rbac/inspect?userId=1")) (400, 405);
      (* someone with Access Control but not everything: only what they hold *)
      set_user (Some (Auth.user ~id:"m1" ~name:"Manager" ~role:"manager" ~permissions:[ "admin.rbac"; "invoices.*" ] ()));
      Test.same (status (api ~meth:"POST" ~body:{|{"name":"Mine","permissions":["invoices.view"]}|} "rbac/roles")) 200;
      Test.check "not what they don't hold" (says "needs the 'users.purge' permission" (api ~meth:"POST" ~body:{|{"name":"Theirs","permissions":["users.purge"]}|} "rbac/roles"));
      Test.same (status (api ~meth:"POST" ~body:{|{"key":"users.purge"}|} "rbac/permissions")) 403;
      set_user (Some boss);
      (* deleting, by the body or by the address *)
      Test.same (status (api ~meth:"DELETE" ~body:"" (Printf.sprintf "rbac/groups?id=%d" gid)), status (api ~meth:"DELETE" "rbac/groups")) (200, 400);
      Test.same (status (api ~meth:"DELETE" ~body:(Printf.sprintf {|{"id":"%d"}|} rid) "rbac/roles"), status (api ~meth:"DELETE" "rbac/roles?id=x"), status (api ~meth:"DELETE" "rbac/roles?id=")) (200, 422, 400);
      Test.same (status (api ~meth:"DELETE" ~body:"[1]" "rbac/roles"), status (api ~meth:"DELETE" ~body:{|{"id":true}|} "rbac/groups"), status (api ~meth:"DELETE" ~body:{|{"key":" "}|} "rbac/permissions")) (400, 422, 400);
      Test.same (status (api ~meth:"DELETE" "rbac/permissions?key=invoices.export"), status (api ~meth:"GET" "rbac/roles"), status (api ~meth:"GET" "rbac/groups")) (200, 405, 405);
      List.iter (fun j -> ignore (Lyn.Rbac.delete_role (Json.get_int j "id"))) (Lyn.Rbac.roles ())))

let () = Test.case "the quick sign-in of development, on this computer only" (fun () ->
  let accounts = [ boss; Auth.user ~id:"c3" ~name:"Clerk" ~role:"clerk" () ] in
  Auth.accounts (fun () -> accounts);
  Fun.protect ~finally:(fun () -> Auth.lister := None) (fun () ->
      let dev ?(peer = "127.0.0.1") b = let s, j, _ = send ~meth:"POST" ~peer ~body:b "/api/dev-login" in (s, j) in
      Test.check "not outside development" (says "only available on localhost in development" (dev {|{"id":"b1"}|}));
      with_env "LYN_ENV" "development" (fun () ->
          Test.same (C.mode ()) "dev-loopback";
          Test.same (List.map (fun (u : Auth.user) -> u.id) (C.dev_accounts (H.Request.make "GET" "/"))) [ "b1" ];
          Test.same (status (dev ~peer:"10.0.0.1" {|{"id":"b1"}|})) 403;
          Test.same (status (dev "{}"), status (dev "junk"), status (dev "[1]"), status (dev {|{"id":["b1"]}|}), status (dev {|{"id":"c3"}|})) (422, 400, 400, 422, 403);
          Test.same (status (dev {|{"id":"b1"}|})) 200;
          Test.same (let s, _, _ = send "/api/dev-login" in s) 405;
          (* the page lists them; from afar the console isn't there *)
          let _, _, a = send ~headers:[ ("Host", "localhost") ] "/login" in
          Test.check "listed on the login page" (Test.contains a.body "Boss");
          let s, _, _ = send ~peer:"10.0.0.1" ~headers:[ ("Host", "localhost") ] "" in
          Test.same s 403;
          Test.same (status (api "schema")) 200)))

let () = Test.case "an administrator after a thousand customers is found: the quick sign-in, Access Control and Studio's impersonation" (fun () ->
  let customers = 1200 in
  let studio p b =
    let r = H.Request.make ~peer:"127.0.0.1" ~body:b ~headers:[ ("Host", "localhost"); ("X-Lyn-Studio", "1") ] "POST" ("/_lyn/studio/api/impersonation/" ^ p) in
    let a = Lyn.Studio.handle r in
    (a.status, match Json.parse a.body with Ok j -> (match Json.get j "currentUser" with Some (Obj _ as u) -> Json.get_string u "id" | _ -> Json.get_string j "error") | Error _ -> a.body) in
  let look () =
    with_env "LYN_ENV" "development" (fun () ->
        let here = H.Request.make "GET" "/" in
        Test.same (List.map (fun (u : Auth.user) -> (u.id, u.name)) (C.dev_accounts here)) [ ("1201", "Last") ];
        let dev id = let s, _, _ = send ~meth:"POST" ~body:(Printf.sprintf {|{"id":"%s"}|} id) "/api/dev-login" in s in
        Test.same (dev "1201", dev "1200", dev "1202") (200, 403, 403)) in
  let find () =
    (* by address, by id, by an id that isn't there but an address that is; and nobody *)
    List.iter (fun (b, want) -> Test.same (studio "start" b) want)
      [ ({|{"email":"LAST@example.com"}|}, (200, "1201")); ({|{"id":"1200"}|}, (200, "1200")); ({|{"id":"9999","email":"last@example.com"}|}, (200, "1201"));
        ({|{"id":"9999"}|}, (404, "No account has the id 9999")); ({|{"email":"no@example.com"}|}, (404, "No account has the email no@example.com")) ];
    ignore (studio "stop" "{}") in
  let row i = if i > customers then ("Last", "Last@Example.com", " Admin\n") else (Printf.sprintf "c%d" i, Printf.sprintf "c%d@example.com" i, "customer") in
  let everyone = List.init (customers + 1) (fun i -> let name, email, role = row (i + 1) in Auth.user ~id:(string_of_int (i + 1)) ~name ~email ~role ()) in
  Fun.protect ~finally:(fun () -> Auth.lister := None; Auth.finder := None; Lyn.Auth.Slot.set None) (fun () ->
      Auth.users (fun id -> List.find_opt (fun (u : Auth.user) -> u.id = id) everyone);
      (* in the users table *)
      Sql.batch "CREATE TABLE users (id INTEGER PRIMARY KEY, name TEXT, email TEXT, role TEXT)";
      Fun.protect ~finally:(fun () -> Sql.batch "DROP TABLE users") (fun () ->
          Sql.transaction (fun () -> List.iter (fun (u : Auth.user) -> ignore (Sql.run "INSERT INTO users (name, email, role) VALUES (?, ?, ?)" [ `Text u.name; `Text u.email; `Text u.role ])) everyone);
          look ();
          find ();
          Test.same (Option.map (fun (u : Auth.user) -> u.name) (Auth.table_account "1201"), Auth.table_account "1202") (Some "Last", None));
      (* and in the app's own list *)
      Auth.accounts (fun () -> everyone);
      look ();
      find ()))

let () = Test.case "groups' slugs are unique, and none takes the console's own tabs" (fun () ->
  let old = !A.panels in
  A.protect (fun _ -> true);
  set_user (Some boss);
  Fun.protect ~finally:(fun () -> A.panels := old; A.guard := None; set_user None) (fun () ->
      A.panels := [];
      List.iteri (fun i g -> A.add (Printf.sprintf "S.f%d" i) ~group:g ~kind:"query" ~title:"T" ~order:(10 + i) ~guards:[] ~params:[] (fun _ -> A.text ""))
        [ "R&D"; "R D"; "Overview"; "\xE6\x97\xA5\xE6\x9C\xAC"; "\xE4\xB8\xAD\xE6\x96\x87"; "rbac"; "Docs"; "r-d" ];
      let s = body (api "schema") in
      let slugs = List.map (fun g -> Json.get_string g "slug") (Json.get_array s "groups") in
      Test.same slugs [ "r-d"; "r-d-2"; "overview-2"; "general"; "general-2"; "rbac-2"; "docs-2"; "r-d-3" ];
      Test.same (List.map (fun i -> Json.get_string i "groupSlug") (Json.get_array s "items")) slugs))
