(* What is told of an error, and to whom. The developer, who is at this computer, reads what went wrong, without
   passwords and keys. Everybody else reads what a server in production says, and where the details are.
   (tests/test_errors.mjs has the same over HTTP.) *)

module H = Lyn.Http
module P = Lyn.Page
module J = Lyn.Json
module M = Lyn.Middleware

let with_env k v f = let old = Sys.getenv_opt k in Unix.putenv k v; Fun.protect ~finally:(fun () -> Unix.putenv k (Option.value ~default:"" old)) f
let developing f = Printexc.record_backtrace true; with_env "LYN_ENV" "development" f

(* the developer's browser, one on another computer, and one whose requests a tunnel on this computer passes on *)
let here = ("127.0.0.1", []) and far = ("192.0.2.7", []) and tunnel = ("127.0.0.1", [ ("X-Forwarded-For", "192.0.2.7") ])
let request ?(accept = "text/html") ?(headers = []) ?(path = "/broken") (peer, passed) = H.Request.make ~peer ~headers:((("Host", "localhost") :: ("Accept", accept) :: headers) @ passed) "GET" path
let all (a : H.Response.t) l = List.for_all (Test.contains a.body) l
let some (a : H.Response.t) l = List.exists (Test.contains a.body) l

(* a key with signs that the text of an exception writes in another way *)
let key = "zq7\"wv8\\uk9\xC3\xA9"
let with_key f = with_env "PAY_TOKEN" key f
let fails () = raise (Failure ("no answer from redis://app:hunter2@db.example:6379 with " ^ key))
let hidden = Printf.sprintf "no answer from redis://%s@db.example:6379 with %s" Lyn.Mask.hidden Lyn.Mask.hidden
let details = [ "Failure"; "no answer"; "db.example"; "told.ml"; "line " ] and secrets = [ "hunter2"; "zq7"; "wv8"; "uk9" ]
let where = "The details are in the terminal, and in a browser on the developer"

let () = Test.case "an error on a page: what it was is for the developer only, without the passwords in it" (fun () ->
  with_key (fun () ->
      let answer ?accept who = P.guarded (request ?accept who) "GET /broken" fails in
      let told who = let a = answer who in (a.status, all a details, some a details, some a secrets, some a [ where ]) in
      developing (fun () ->
          Test.same (List.map told [ here; far; tunnel ]) [ (500, true, true, false, false); (500, false, false, false, true); (500, false, false, false, true) ];
          (* a program, which didn't ask for a page: the same in a line *)
          let line who = let a = answer ~accept:"*/*" who in (a.status, a.body) in
          Test.same (List.map line [ far; tunnel ]) [ (500, "Something went wrong"); (500, "Something went wrong") ];
          let status, text = line here in
          Test.same (status, String.starts_with ~prefix:(hidden ^ " (tests/told.ml:") text) (500, true);
          (* another service on this computer is no developer: it passes on what it is told *)
          Test.same (P.for_developer (request here), P.for_developer (request ~headers:[ ("X-Lyn-Service", "shop") ] here)) (true, false));
      List.iter (fun env -> with_env "LYN_ENV" env (fun () -> Test.same (List.map told [ here; far ]) (List.init 2 (fun _ -> (500, false, false, false, false))))) [ "production"; "test" ]))

let () = Test.case "an error in the Admin Console: the same, whoever a guard lets in" (fun () ->
  with_key (fun () ->
      let told who =
        Lyn.Ctx.run (fun _ ->
            Lyn.Request.Slot.set (request who);
            let a = try fails () with e -> Lyn.Console.trouble e in
            (a.status, J.get_string (Result.get_ok (J.parse a.body)) "error"))
      in
      developing (fun () -> Test.same (List.map told [ here; far; tunnel ]) [ (500, hidden); (500, "Internal Server Error"); (500, "Internal Server Error") ]);
      Test.same (told here) (500, "Internal Server Error")))

(* two middlewares: the outer one sees each answer, the inner one stops what a request asks it to *)
let with_gate f =
  let old = !M.all and seen = ref [] in
  Fun.protect ~finally:(fun () -> M.all := old) (fun () ->
      M.use ~name:"outer" (fun next r -> let a = next r in seen := a.H.Response.status :: !seen; H.Response.with_header "X-Outer" "yes" a);
      M.use ~name:"gate" (fun next r ->
          match H.Request.header r "x-try" with
          | Some "denied" -> raise (Lyn.Fail.Denied (403, "Not this way"))
          | Some "refused" -> refuse "The gate says no"
          | Some "lost" -> Page.not_found ()
          | Some "fails" -> fails ()
          | _ -> next r);
      f seen)

let () = Test.case "a middleware says no as a page does: a page or a text, which the middleware around it sees" (fun () ->
  with_gate (fun seen ->
      let ask ?accept try_ = Lyn.Server.handle (request ?accept ~path:"/" ~headers:[ ("X-Try", try_) ] here) in
      let tries = [ "denied"; "refused"; "lost"; "fails"; "" ] in
      let pages = List.map ask tries in
      Test.same (List.map (fun (a : H.Response.t) -> a.status) pages) [ 403; 422; 404; 500; 200 ];
      Test.same (List.rev !seen) [ 403; 422; 404; 500; 200 ];
      Test.check "each went through the outer one, and is a page"
        (List.for_all (fun a -> H.Response.header a "X-Outer" = Some "yes" && String.starts_with ~prefix:"text/html" (Option.value ~default:"" (H.Response.header a "Content-Type"))) pages);
      Test.same (List.map2 some pages [ [ "Not this way" ]; [ "The gate says no" ]; [ "There is no such page" ]; [ "Something went wrong" ]; [ "<p>" ] ]) [ true; true; true; true; true ];
      Test.same (List.map (fun t -> (ask ~accept:"*/*" t).body) (List.filteri (fun i _ -> i < 4) tries)) [ "Not this way"; "The gate says no"; "Not found"; "Something went wrong" ];
      (* also when nothing behind them made an answer of what went wrong *)
      let guard f r = try f r with Failure m -> H.Response.text ~status:500 m in
      let behind () = let a = M.wrap ~guard (fun _ -> failwith "behind") (request here) in (a.status, a.body, H.Response.header a "X-Outer") in
      let both = !M.all in
      Test.same (behind ()) (500, "behind", Some "yes");
      M.all := List.filter (fun (n, _) -> n = "outer") both;
      Test.same (behind ()) (500, "behind", Some "yes");
      M.all := both;
      (* an app's own tests get what a visitor gets *)
      let a = Test.send ~headers:[ ("x-try", "denied") ] "GET" "/" in
      Test.same (a.status, a.body, H.Response.header a "X-Outer", (Test.get "/").status) (403, "Not this way", Some "yes", 200)))

let () = Test.case "Studio's profiler says what failed, not only that it was a 500" (fun () ->
  let module F = Lyn.Profiler in
  let entries = !F.entries and on = !F.on in
  Fun.protect ~finally:(fun () -> F.entries := entries; F.on := on) (fun () ->
      F.on := true;
      with_key (fun () ->
          with_gate (fun _ ->
              let error try_ = ignore (Lyn.Server.handle (request ~path:"/" ~headers:[ ("X-Try", try_) ] here)); J.get (List.hd !F.entries) "error" in
              Test.same (List.map error [ "fails"; "refused"; "" ]) [ Some (J.Str hidden); Some J.Null; Some J.Null ];
              (* an answer that is a 500 without an error *)
              M.use ~name:"busy" (fun _ _ -> H.Response.text ~status:503 "later");
              Test.same (error "") (Some (J.Str "HTTP 503"))))))

let () = Test.case "a page asks from the number there was before its code ran: a change while it reads is news to it" (fun () ->
  let module L = Lyn.Live in
  let before = L.last () in
  let numbers = Lyn.Ctx.run (fun _ -> L.begins (); let a = L.now () in L.send "inside read"; (a, L.now ())) in
  Test.same numbers (before, before);
  let asks since = Lyn.Ctx.run (fun _ -> L.begins (); L.answer (H.Request.make "GET" (Printf.sprintf "/_lyn/live?channels=%s&since=%d" (L.name "inside read") since))) in
  let a = asks before in
  Test.same (a.status, some a [ L.name "inside read" ], J.get_int (Result.get_ok (J.parse a.body)) "cursor" = L.last ()) (200, true, true);
  Test.check "and once it has asked, no more" (not (some (asks (L.last ())) [ L.name "inside read" ])))

let () = Test.case "what is sent in a transaction that the app's own SQL began isn't lost" (fun () ->
  let module L = Lyn.Live in
  let since = L.last () in
  ignore (Sql.count "SELECT 1" []);
  Sql.batch "BEGIN";
  Live.send "inside begun";
  Sql.batch "COMMIT";
  (try Sql.transaction (fun () -> Live.send "inside taken back"; failwith "no") with Failure _ -> ());
  Sql.transaction (fun () -> Live.send "inside saved"; Test.same (List.filter (fun (e : L.event) -> e.channel = "inside saved") (L.kept ())) []);
  Test.same (List.filter_map (fun (e : L.event) -> if e.id > since then Some e.channel else None) (L.kept ())) [ "inside saved"; "inside begun" ])
