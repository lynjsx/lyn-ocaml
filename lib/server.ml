(** The running app: what every request goes through, and the program's start. *)

(** Without the port; all of it is read, so that localhost:80@evil.test and [::1].evil.test are names of their own *)
let host_name h = let b = Local_visitor.bare h in if h <> "" && h.[0] = '[' && b <> h then "[" ^ b ^ "]" else b
let local_name h = List.mem h [ "localhost"; "127.0.0.1"; "[::1]" ] || String.ends_with ~suffix:".localhost" h

let hosts = lazy (List.filter (( <> ) "") (List.map (fun s -> String.lowercase_ascii (String.trim s)) (String.split_on_char ',' (Config.string "HOSTS"))))

(** A name some other site made point here (DNS rebinding) isn't ours *)
let known_host (r : Http.Request.t) =
  let h = String.lowercase_ascii (host_name (Option.value ~default:"" (Http.Request.header r "host"))) in
  let named = Lazy.force hosts in
  if Config.production () then named = [] || List.mem h named else local_name h || List.mem h named

let build_id = lazy (Config.string ~default:(Crypto.random_hex 4) "LYN_BUILD")

let rec stamp dir =
  Array.fold_left
    (fun s n -> let p = Filename.concat dir n in match Unix.stat p with
      | { st_kind = S_DIR; _ } -> s ^ stamp p
      | st -> Printf.sprintf "%s%s:%f;" s n st.st_mtime
      | exception Unix.Unix_error _ -> s)
    "" (try let l = Sys.readdir dir in Array.sort compare l; l with Sys_error _ -> [||])

let prefixed p s = String.starts_with ~prefix:p s
let after p s = String.sub s (String.length p) (String.length s - String.length p)

let dispatch (r : Http.Request.t) : Http.Response.t =
  if not (known_host r) then
    Http.Response.text ~status:403 "This server isn't known under that name. Name it in HOSTS, as in HOSTS=example.org"
  else if r.path = "/_lyn/rpc" then Rpc.answer r
  else if r.path = "/_lyn/live" && r.meth = "GET" then Live.answer r
  else if r.path = "/_lyn/health" then Http.Response.text "ok"
  else if r.path = "/_lyn/hmr" && Page.for_developer r then
    Http.Response.json (Obj [ ("code", Str (Lazy.force build_id)); ("css", Str (Crypto.sha256_hex (stamp App.it.public))) ]) |> Http.Response.with_header "Cache-Control" "no-store"
  else if prefixed "/_lyn/files/" r.path && r.meth <> "POST" then Storage.answer r (Http.url_decode ~plus:false (after "/_lyn/files/" r.path))
  else if r.path = "/_lyn/admin" || prefixed "/_lyn/admin/" r.path then Console.handle r
  else if (r.path = "/_lyn/studio" || prefixed "/_lyn/studio/" r.path) && Studio.on () then Studio.handle r
  else if prefixed "/_lyn/" r.path then (
    match List.assoc_opt (after "/_lyn/" r.path) Runtime_assets.files with
    | Some s when r.meth = "GET" || r.meth = "HEAD" ->
        Http.Response.make ~kind:"text/javascript; charset=utf-8" s |> Http.Response.with_header "Cache-Control" (if List.mem_assoc "v" r.query then "public, max-age=31536000, immutable" else "no-cache")
    | _ -> Http.Response.text ~status:404 "Not found")
  else match Http.Static.serve App.it.public r with Some a -> a | None -> Page.answer r

(** Through the app's middlewares. In each of them, as in a page, what goes wrong becomes an answer. *)
let through_middlewares (r : Http.Request.t) =
  let guard f (r : Http.Request.t) = Page.guarded r (r.meth ^ " " ^ r.path) (fun () -> f r) in
  Middleware.wrap ~guard dispatch r

let handle (r : Http.Request.t) : Http.Response.t =
  Ctx.run (fun c ->
      Request.Slot.set r;
      Live.begins ();
      let t = Unix.gettimeofday () in
      let route () : Json.t =
        if r.path = "/_lyn/rpc" then
          let fn = match Json.parse r.body with Ok j -> Json.get_string j "fn" | Error _ -> "" in
          Obj [ ("kind", Str "rpc"); ("pattern", Str "/_lyn/rpc"); ("handler", Str fn); ("params", Obj []) ]
        else
          match List.find_map (fun (x : Page.route) -> if x.meth = r.meth || (x.meth = "GET" && r.meth = "HEAD") then Option.map (fun ps -> (x, ps)) (Page.matches x (Page.segs r.path)) else None) !Page.routes with
          | Some (x, ps) ->
              Obj [ ("kind", Str (match x.answer with Page.Page _ -> "page" | Endpoint _ -> "endpoint")); ("pattern", Str x.path); ("handler", Str x.name); ("params", Obj (List.map (fun (k, v) -> (k, Json.Str v)) ps)) ]
          | None -> Null
      in
      let user () : Json.t = match Auth.current () with Some u -> Auth.user_json u | None -> Null in
      let a = Profiler.around r ~user ~impersonating:(fun () -> Auth.impersonator () <> None) ~route (fun () -> through_middlewares r) in
      let a = List.fold_left (fun a (k, v) -> Http.Response.add_header k v a) a (List.rev c.headers) in
      let default k v a = if Http.Response.header a k = None then Http.Response.with_header k v a else a in
      let a = a |> default "X-Content-Type-Options" "nosniff" |> default "Referrer-Policy" "strict-origin-when-cross-origin" |> default "X-Frame-Options" "SAMEORIGIN" in
      let a = if Http.Request.https r then default "Strict-Transport-Security" "max-age=31536000" a else a in
      if not (prefixed "/_lyn/hmr" r.path || prefixed "/_lyn/live" r.path) then Log.info "%s %s %d %.0f ms" r.meth r.path a.status ((Unix.gettimeofday () -. t) *. 1000.);
      a)

let limits () : Http.limits =
  { head = 16 * 1024; body = Config.int ~default:(10 * 1024 * 1024) "MAX_BODY"; seconds = float_of_int (Config.int ~default:20 "REQUEST_SECONDS"); connections = Config.int ~default:256 "MAX_CONNECTIONS" }

(** Whether somebody answers there. The system may allow a second server on a port when one of the two is on every
    address (0.0.0.0) and the other on one of them: visitors would get either. *)
let taken addr port =
  let addr = if addr = Unix.inet_addr_any then Unix.inet_addr_loopback else if addr = Unix.inet6_addr_any then Unix.inet6_addr_loopback else addr in
  let s = Unix.socket ~cloexec:true (Unix.domain_of_sockaddr (ADDR_INET (addr, port))) SOCK_STREAM 0 in
  Fun.protect ~finally:(fun () -> Unix.close s) (fun () ->
      Unix.set_nonblock s;
      match Unix.connect s (ADDR_INET (addr, port)) with
      | () -> true
      | exception Unix.Unix_error ((EINPROGRESS | EWOULDBLOCK), _, _) -> ( match Unix.select [] [ s ] [] 0.3 with _, [ _ ], _ -> Unix.getsockopt_error s = None | _ -> false)
      | exception Unix.Unix_error _ -> false)

let listen host port =
  let addr = try Unix.inet_addr_of_string host with Failure _ -> failwith (Printf.sprintf "%S isn't an address to listen on: 127.0.0.1, or 0.0.0.0 for every one" host) in
  if port <> 0 && taken addr port then failwith (Printf.sprintf "Port %d is in use: choose another one with --port" port);
  let s = Unix.socket ~cloexec:true (Unix.domain_of_sockaddr (ADDR_INET (addr, port))) SOCK_STREAM 0 in
  Unix.setsockopt s SO_REUSEADDR true;
  (try Unix.bind s (ADDR_INET (addr, port)) with Unix.Unix_error (EADDRINUSE, _, _) -> failwith (Printf.sprintf "Port %d is in use: choose another one with --port" port)
    | Unix.Unix_error (EACCES, _, _) -> failwith (Printf.sprintf "Port %d needs more rights: choose one above 1023" port));
  Unix.listen s 128;
  s

let show host port = Printf.sprintf "http://%s:%d" (if String.contains host ':' then "[" ^ host ^ "]" else host) port

let start () =
  ignore (Config.env ());
  if Config.production () then ignore (Config.key ());
  Sys.set_signal Sys.sigpipe Signal_ignore;
  Printexc.record_backtrace true;
  let stop _ = exit 0 in
  Sys.set_signal Sys.sigterm (Signal_handle stop);
  Sys.set_signal Sys.sigint (Signal_handle stop);
  if Page.development () then Profiler.start ();
  Activity.start ();
  (* `lyno serve` started it: Studio is in use here, its Sent Mail keeps nothing older than a day, and what a server that was
     killed left behind goes *)
  if Sys.getenv_opt "LYN_SOCKET" = Some "1" then (Activity.renew (); ignore (Activity.mails ()); Remote.sweep ());
  Profiler.rpc_names := (fun n -> match Hashtbl.find_opt Rpc.all n with Some f -> f.names | None -> []);
  Queue.start ();
  Schedule.start ()

let main () =
  let host = ref (Config.string ~default:App.it.host "HOST") and port = ref (Config.int ~default:App.it.port "PORT") in
  let named = ref (App.it.port_named || Config.get "PORT" <> None) in
  let rec args = function
    | "--port" :: p :: rest -> named := true; (match int_of_string_opt p with Some n when n >= 0 && n < 65536 -> port := n | _ -> failwith ("not a port: " ^ p)); args rest
    | "--host" :: h :: rest -> host := h; args rest
    | [] -> ()
    | a :: _ -> failwith (Printf.sprintf "%s isn't understood. There are --port 8080 and --host 127.0.0.1" a)
  in
  match !Task_process.task with
  | Some (id, _) ->
      ignore (Config.env ());
      if Config.production () then ignore (Config.key ());
      Printexc.record_backtrace true;
      Activity.start ();
      Schedule.main id
  | None ->
  match Sys.getenv_opt "LYN_COMMAND" with
  | Some command when command <> "" ->
      Unix.putenv "LYN_COMMAND" "";
      ignore (Config.env ());
      if Config.production () then ignore (Config.key ());
      Printexc.record_backtrace true;
      Activity.start ();
      exit (Commands.main command)
  | _ ->
  match Sys.getenv_opt "LYN_RENDER" with
  | Some path when path <> "" ->
      (* renders one page and prints it: Studio's component demos are made this way *)
      ignore (Config.env ());
      let r = Http.Request.make ~headers:[ ("host", "localhost"); ("accept", "text/html") ] "GET" path in
      if !Confine.demo then Log.quiet := true;
      let a = handle r in
      (match !Confine.failed with
       | Some e when !Confine.demo -> prerr_endline (match e with Failure m -> m | e -> Printexc.to_string e)
       | _ -> print_string a.body);
      exit (if a.status < 400 then 0 else 1)
  | _ ->
  match
    (* `lyno serve` listens already, and gives the socket along *)
    let given = Sys.getenv_opt "LYN_SOCKET" = Some "1" in
    if not given then args (List.tl (Array.to_list Sys.argv));
    start ();
    if (not given) && not !named then prerr_endline ("lyno: " ^ App.no_port);
    let s = if given then Unix.stdin else listen !host !port in
    if given then (
      (* nobody is left behind when `lyno serve` is gone *)
      let parent = Unix.getppid () in
      ignore (Thread.create (fun () -> while Unix.getppid () = parent do Thread.delay 0.5 done; exit 0) ()));
    if not given then (match Unix.getsockname s with ADDR_INET (_, p) -> Printf.printf "Listening on %s\n%!" (show !host p) | _ -> ())
    else prerr_endline "lyno: ready";
    (* in production the migrations run now, and the log says what goes wrong with them, instead of at the first visitor's
       question. In development they wait for the first question: a file is often half written. *)
    if (not given) && Config.production () && try Migrator.files () <> [] with _ -> true then
      ignore (Thread.create (fun () -> try ignore (Sql.db ()) with e -> Log.error "database: %s" (Mask.error e)) ());
    s
  with
  | s -> Http.serve s (limits ()) handle
  | exception Failure m -> prerr_endline ("lyno: " ^ m); exit 1
