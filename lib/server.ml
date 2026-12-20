(** The running app: what every request goes through, and the program's start. *)

let local_peer (r : Http.Request.t) = String.starts_with ~prefix:"127." r.peer || r.peer = "::1"

(** A proxy on this computer makes every visitor look local: what it adds gives it away *)
let forwarded r = List.exists (fun h -> Http.Request.header r h <> None) [ "x-forwarded-for"; "x-forwarded-host"; "x-forwarded-proto"; "x-real-ip"; "forwarded"; "via" ]

let host_name h = if h <> "" && h.[0] = '[' then (match String.index_opt h ']' with Some i -> String.sub h 0 (i + 1) | None -> h) else match String.index_opt h ':' with Some i -> String.sub h 0 i | None -> h
let local_name h = List.mem h [ "localhost"; "127.0.0.1"; "[::1]" ] || String.ends_with ~suffix:".localhost" h

let hosts = lazy (List.filter (( <> ) "") (List.map (fun s -> String.lowercase_ascii (String.trim s)) (String.split_on_char ',' (Config.string "HOSTS"))))

(** A name some other site made point here (DNS rebinding) isn't ours *)
let known_host (r : Http.Request.t) =
  let h = String.lowercase_ascii (host_name (Option.value ~default:"" (Http.Request.header r "host"))) in
  let named = Lazy.force hosts in
  if Config.production () then named = [] || List.mem h named else local_name h || List.mem h named

let build_id = lazy (Config.string ~default:(Crypto.random_hex 4) "LYN_BUILD")

(** Which project a development server serves, for `lyno serve --reuse`: a hash, so that its folder stays private *)
let project_id dir =
  let st = Unix.stat dir in
  String.sub (Crypto.sha256_hex (Printf.sprintf "%d:%d" st.st_dev st.st_ino)) 0 16

let with_project = let id = lazy (project_id ".") in fun a -> Http.Response.with_header "X-Lyn-Project" (Lazy.force id) a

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
  else if r.path = "/_lyn/hmr" && Page.development () then
    Http.Response.json (Obj [ ("code", Str (Lazy.force build_id)); ("css", Str (Crypto.sha256_hex (stamp App.it.public))) ]) |> Http.Response.with_header "Cache-Control" "no-store" |> with_project
  else if prefixed "/_lyn/files/" r.path && r.meth <> "POST" then Storage.answer r (Http.url_decode ~plus:false (after "/_lyn/files/" r.path))
  else if r.path = "/_lyn/admin" || prefixed "/_lyn/admin/" r.path then Page.guarded r "admin" (fun () -> Admin.answer r)
  else if (r.path = "/_lyn/studio" || prefixed "/_lyn/studio/" r.path) && Page.development () && local_peer r && (not (Http.Request.behind_proxy r)) && (not (forwarded r)) && not (Request.cross_site r && r.meth <> "GET") then
    Page.guarded r "studio" (fun () -> Studio.answer r)
  else if prefixed "/_lyn/" r.path then (
    match List.assoc_opt (after "/_lyn/" r.path) Runtime_assets.files with
    | Some s when r.meth = "GET" || r.meth = "HEAD" ->
        Http.Response.make ~kind:"text/javascript; charset=utf-8" s |> Http.Response.with_header "Cache-Control" (if List.mem_assoc "v" r.query then "public, max-age=31536000, immutable" else "no-cache")
    | _ -> Http.Response.text ~status:404 "Not found")
  else match Http.Static.serve App.it.public r with Some a -> a | None -> Page.answer r

let handle (r : Http.Request.t) : Http.Response.t =
  Ctx.run (fun c ->
      Request.Slot.set r;
      let t = Unix.gettimeofday () in
      let a = Page.guarded r (r.meth ^ " " ^ r.path) (fun () -> dispatch r) in
      let a = List.fold_left (fun a (k, v) -> Http.Response.add_header k v a) a (List.rev c.headers) in
      let default k v a = if Http.Response.header a k = None then Http.Response.with_header k v a else a in
      let a = a |> default "X-Content-Type-Options" "nosniff" |> default "Referrer-Policy" "strict-origin-when-cross-origin" |> default "X-Frame-Options" "SAMEORIGIN" in
      let a = if Http.Request.https r then default "Strict-Transport-Security" "max-age=31536000" a else a in
      if not (prefixed "/_lyn/hmr" r.path || prefixed "/_lyn/live" r.path) then Log.info "%s %s %d %.0f ms" r.meth r.path a.status ((Unix.gettimeofday () -. t) *. 1000.);
      a)

let limits () : Http.limits =
  { head = 16 * 1024; body = Config.int ~default:(10 * 1024 * 1024) "MAX_BODY"; seconds = float_of_int (Config.int ~default:20 "REQUEST_SECONDS"); connections = Config.int ~default:256 "MAX_CONNECTIONS" }

let listen host port =
  let addr = try Unix.inet_addr_of_string host with Failure _ -> failwith (Printf.sprintf "%S isn't an address to listen on: 127.0.0.1, or 0.0.0.0 for every one" host) in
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
  Queue.start ();
  Schedule.start ()

(** What `lyno serve` wrote down for breakpoints *)
let load_debug () =
  match Sys.getenv_opt "LYN_DEBUG" with
  | Some f when Page.development () -> (
      match Json.parse (In_channel.with_open_bin f In_channel.input_all) with
      | Ok (Obj l) -> List.iter (fun (n, s) -> Option.iter (Hashtbl.replace Ui.debug n) (Json.as_string s)) l
      | _ | (exception Sys_error _) -> ())
  | _ -> ()

let main () =
  let host = ref (Config.string ~default:App.it.host "HOST") and port = ref (Config.int ~default:App.it.port "PORT") in
  let rec args = function
    | "--port" :: p :: rest -> (match int_of_string_opt p with Some n when n >= 0 && n < 65536 -> port := n | _ -> failwith ("not a port: " ^ p)); args rest
    | "--host" :: h :: rest -> host := h; args rest
    | [] -> ()
    | a :: _ -> failwith (Printf.sprintf "%s isn't understood. There are --port 8000 and --host 127.0.0.1" a)
  in
  match
    (* `lyno serve` listens already, and gives the socket along *)
    let given = Sys.getenv_opt "LYN_SOCKET" = Some "1" in
    if not given then args (List.tl (Array.to_list Sys.argv));
    start ();
    load_debug ();
    let s = if given then Unix.stdin else listen !host !port in
    if given then (
      (* nobody is left behind when `lyno serve` is gone *)
      let parent = Unix.getppid () in
      ignore (Thread.create (fun () -> while Unix.getppid () = parent do Thread.delay 0.5 done; exit 0) ()));
    if not given then (match Unix.getsockname s with ADDR_INET (_, p) -> Printf.printf "Listening on %s\n%!" (show !host p) | _ -> ())
    else prerr_endline "lyno: ready";
    s
  with
  | s -> Http.serve s (limits ()) handle
  | exception Failure m -> prerr_endline ("lyno: " ^ m); exit 1
