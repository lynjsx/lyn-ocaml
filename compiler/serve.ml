(** `lyno serve`: builds the app, runs it, and does both again when a file changes. It holds the port itself, so a
    visitor who comes in between waits a moment, and one who comes while there is a mistake sees it. *)

open Build

type app = { pid : int; said : string list ref; mutable ended : bool; reader : Thread.t }

(** The browser code with source maps, for the app that runs here; a program that is put somewhere has none of it *)
let scripts = ".lyn-cache/debug.json"

let keep n l = List.filteri (fun i _ -> i < n) l

let start exe socket build : app =
  let r, w = Unix.pipe ~cloexec:true () in
  let env = Array.append (Array.of_list (List.filter (fun s -> not (String.starts_with ~prefix:"LYN_SOCKET=" s || String.starts_with ~prefix:"LYN_BUILD=" s || String.starts_with ~prefix:"LYN_DEBUG=" s)) (Array.to_list (Unix.environment ())))) [| "LYN_SOCKET=1"; "LYN_BUILD=" ^ build; "LYN_DEBUG=" ^ scripts |] in
  let pid = Unix.create_process_env exe [| exe |] env socket Unix.stdout w in
  Unix.close w;
  let said = ref [] in
  let listen () =
    let ic = Unix.in_channel_of_descr r in
    (try
       while true do
         let l = input_line ic in
         if l <> "lyno: ready" then (prerr_endline l; said := keep 40 (l :: !said))
       done
     with End_of_file | Sys_error _ -> ());
    close_in_noerr ic
  in
  { pid; said; ended = false; reader = Thread.create listen () }

let stop a =
  if not a.ended then (
    (try Unix.kill a.pid Sys.sigterm with Unix.Unix_error _ -> ());
    let rec wait n = match Unix.waitpid [ WNOHANG ] a.pid with
      | 0, _ -> if n = 0 then ((try Unix.kill a.pid Sys.sigkill with Unix.Unix_error _ -> ()); ignore (Unix.waitpid [] a.pid)) else (Thread.delay 0.02; wait (n - 1))
      | _ -> ()
      | exception Unix.Unix_error _ -> ()
    in
    wait 150;
    a.ended <- true);
  Thread.join a.reader

(** Files whose change makes a new program: their names and times *)
let snapshot root =
  let out = Buffer.create 1024 in
  let rec walk dir =
    let names = try Sys.readdir (Filename.concat root dir) with Sys_error _ -> [||] in
    Array.sort compare names;
    Array.iter (fun n ->
        let rel = if dir = "" then n else dir ^ "/" ^ n in
        let ext = Filename.extension n in
        if n.[0] <> '.' && n.[0] <> '_' || rel = ".env" then
          match Unix.stat (Filename.concat root rel) with
          | { st_kind = S_DIR; _ } -> if not (dir = "" && List.mem n Project.skipped) then walk rel
          | st -> if List.mem ext [ ".ml"; ".mli"; ".lyno" ] || rel = "lyn.json" || rel = ".env" then Printf.bprintf out "%s %f %d\n" rel st.st_mtime st.st_size
          | exception Unix.Unix_error _ -> ()) names
  in
  walk "";
  Buffer.contents out

(** Answers with the mistakes until told to stop *)
let explain socket text (over : bool ref) =
  let id = "error-" ^ String.sub (hash text) 0 8 in
  let handle (r : Lyn.Http.Request.t) =
    if not (Lyn.Server.known_host r) then Lyn.Http.Response.text ~status:403 "This server isn't known under that name"
    else if r.path = "/_lyn/hmr" then Lyn.Http.Response.json (Obj [ ("code", Str id); ("css", Str "") ]) |> Lyn.Http.Response.with_header "Cache-Control" "no-store" |> Lyn.Server.with_project
    else match List.assoc_opt (let p = "/_lyn/" in if String.starts_with ~prefix:p r.path then String.sub r.path 6 (String.length r.path - 6) else "") Lyn.Runtime_assets.files with
      | Some s -> Lyn.Http.Response.make ~kind:"text/javascript; charset=utf-8" s
      | None ->
          Lyn.Http.Response.html ~status:500
            (Printf.sprintf "<!doctype html><html lang=\"en\"><head><meta charset=\"utf-8\"><title>Lyn error</title><meta name=\"lyn-hmr\" content=\"/_lyn/hmr\"><style>body{font:16px/1.5 system-ui,sans-serif;max-width:70rem;margin:8vh auto;padding:0 1.5rem}pre{white-space:pre-wrap;background:#1c1917;color:#fecaca;padding:1.2rem;border-radius:10px}</style></head><body><h1>This doesn't compile yet</h1><pre>%s</pre><script src=\"/_lyn/lyn.js\" data-lyn-runtime></script><script src=\"/_lyn/nav.js\"></script><script src=\"/_lyn/hmr.js\"></script></body></html>" (Lyn.Html.escape text))
  in
  let limits : Lyn.Http.limits = { head = 16384; body = 65536; seconds = 5.; connections = 50 } in
  Lyn.Http.serve ~until:over socket limits handle

(** Who answers at an address: the development server of the folder we are in, another program, or nobody. One that
    makes its app for the first time answers when that is done. *)
let who host port =
  let host = match host with "0.0.0.0" -> "127.0.0.1" | "::" -> "::1" | h -> h in
  match Unix.inet_addr_of_string host with
  | exception Failure _ -> `Nobody
  | addr -> (
      let s = Unix.socket ~cloexec:true (Unix.domain_of_sockaddr (ADDR_INET (addr, port))) SOCK_STREAM 0 in
      Fun.protect ~finally:(fun () -> Unix.close s) @@ fun () ->
      match Unix.connect s (ADDR_INET (addr, port)) with
      | exception Unix.Unix_error _ -> `Nobody
      | () -> (
          let b = Bytes.create 4096 in
          let rec head got = match Unix.read s b 0 4096 with
            | 0 -> got
            | n -> let got = got ^ Bytes.sub_string b 0 n in if String.length got > 16384 || Lexer.find got 0 "\r\n\r\n" <> None then got else head got
          in
          match
            Unix.setsockopt_float s SO_RCVTIMEO 60.;
            let ask = Printf.sprintf "GET /_lyn/hmr HTTP/1.1\r\nHost: 127.0.0.1:%d\r\nConnection: close\r\n\r\n" port in
            ignore (Unix.write_substring s ask 0 (String.length ask));
            head ""
          with
          | got when Lexer.find (String.lowercase_ascii got) 0 ("\r\nx-lyn-project: " ^ Lyn.Server.project_id "." ^ "\r\n") <> None -> `This_project
          | _ | (exception Unix.Unix_error _) -> `Another))

let words n = if n = 1 then "1 mistake" else Printf.sprintf "%d mistakes" n

let main ?(reuse = false) root host port =
  Sys.chdir root;
  if Sys.file_exists ".env" then Lyn.Config.load ".env";
  if Lyn.Config.production () then failwith "serve is for development: `lyno build` makes the program for LYN_ENV=production";
  Sys.set_signal Sys.sigpipe Signal_ignore;
  let settings = Project.load "." in
  let int k d = Lyn.Json.get_int ~default:d settings.config.json k in
  let host = match host with Some h -> h | None -> Lyn.Config.string ~default:(Lyn.Json.get_string ~default:"127.0.0.1" settings.config.json "host") "HOST" in
  let port = match port with Some p -> p | None -> Lyn.Config.int ~default:(int "port" 8000) "PORT" in
  if reuse && port <> 0 then (
    match who host port with
    | `This_project -> Printf.printf "Already running on %s\n%!" (Lyn.Server.show host port); exit 0
    | `Another -> failwith (Printf.sprintf "Port %d is in use by another server. Stop it, or choose another port with --port" port)
    | `Nobody -> ());
  let socket = Lyn.Server.listen host port in
  let port = match Unix.getsockname socket with ADDR_INET (_, p) -> p | _ -> port in
  let app = ref None and errors = ref None in
  let finish _ = (match !app with Some a -> (try Unix.kill a.pid Sys.sigterm with Unix.Unix_error _ -> ()) | None -> ()); exit 0 in
  Sys.set_signal Sys.sigterm (Signal_handle finish);
  Sys.set_signal Sys.sigint (Signal_handle finish);
  let halt () =
    (match !app with Some a -> stop a; app := None | None -> ());
    (match !errors with Some (over, th) -> over := true; Thread.join th; errors := None | None -> ())
  in
  let wrong text = halt (); let over = ref false in errors := Some (over, Thread.create (fun () -> explain socket text over) ()) in
  let first = ref true in
  let current = ref "" in
  let build () =
    let t0 = Unix.gettimeofday () in
    match make ~debug:scripts "." with
    | { program = Some exe; _ } ->
        let id = String.sub (read_key exe) 0 12 in
        if id <> !current || !app = None then (
          halt ();
          app := Some (start (if Filename.is_relative exe then Filename.concat (Sys.getcwd ()) exe else exe) socket id);
          current := id);
        if !first then Printf.printf "Listening on %s\n%!" (Lyn.Server.show host port)
        else Printf.printf "Built in %.1f s\n%!" (Unix.gettimeofday () -. t0);
        first := false
    | { project; _ } ->
        let l = List.map say project.problems in
        let text = String.concat "\n" l in
        prerr_endline text; Printf.eprintf "%s\n%!" (words (List.length l));
        if !first then Printf.printf "Listening on %s\n%!" (Lyn.Server.show host port);
        first := false; current := "";
        wrong text
    | exception No_tools m -> if !first then (prerr_endline ("lyno: " ^ m); exit 1) else wrong m
  in
  let seen = ref (snapshot ".") in
  build ();
  while true do
    Thread.delay 0.25;
    let now = snapshot "." in
    if now <> !seen then (
      (* an editor may be writing still *)
      let rec still s = Thread.delay 0.05; let n = snapshot "." in if n <> s then still n else n in
      seen := still now;
      build ())
    else
      match !app with
      | Some a when not a.ended -> (
          match Unix.waitpid [ WNOHANG ] a.pid with
          | 0, _ -> ()
          | _ -> a.ended <- true; Thread.join a.reader;
              let text = "The app stopped:\n" ^ String.concat "\n" (List.rev (keep 12 !(a.said))) in
              prerr_endline "The app stopped. It starts again after the next change."; app := None; current := ""; wrong text
          | exception Unix.Unix_error _ -> ())
      | _ -> ()
  done
